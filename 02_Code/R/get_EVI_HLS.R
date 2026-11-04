#' Download harmonized landsat/sentinel imagery
#'
#' @description Loads HLS data from NASA EARTHDATA and calculates
#' mean Enhanced Vegetation Index (EVI) for a set polygon at every timestep.
#'
#' @param edl_username earth data login username
#' @param edl_password earth data login password
#' @param start_date imagery start date
#' @param end_date imagery end date
#' @param roi region of interest (spatial vector created using terra::vect)
#'
#' @returns data.frame of mean EVI for each date that has available HLS data
#' @export
#'
#' @author Abigail Lewis
#'
get_HLS_EVI <- function(edl_username,
                        edl_password,
                        start_date,
                        end_date,
                        roi) {
  
  #### AUTHENTICATION ####
  
  earthdatalogin::edl_netrc(
    username = edl_username,
    password = edl_password
  )
  
  #### SET SPATIAL/TEMPORAL EXTENT ####
  
  start_date <- paste0(as.Date(start_date), "T00:00:00Z")
  end_date <- paste0(as.Date(end_date), "T23:59:59Z")
  
  s <- rstac::stac("https://cmr.earthdata.nasa.gov/stac/LPCLOUD/")
  
  HLS_col <- c("HLSS30_2.0", "HLSL30_2.0")
  
  roi_extent <- terra::ext(roi)
  
  bbox <- c(
    roi_extent$xmin,
    roi_extent$ymin,
    roi_extent$xmax,
    roi_extent$ymax
  )
  
  roi_datetime <- paste(start_date, end_date, sep = "/")
  
  #### LOAD IMAGE LIST ####
  
  items <- s |>
    rstac::stac_search(
      collections = HLS_col,
      bbox = bbox,
      datetime = roi_datetime,
      limit = 1000
    ) |>
    rstac::post_request()
  
  if (length(items$features) == 0) {
    stop("No HLS scenes found for the specified ROI and date range.")
  }
  
  sf_items <- rstac::items_as_sf(items)
  
  # Add granule IDs
  sf_items$granule <- vapply(
    items$features,
    function(x) x$id,
    character(1)
  )
  
  # Extract asset URLs
  asset_urls <- t(vapply(
    items$features,
    extract_asset_urls,
    FUN.VALUE = c(
      blue = "",
      nir = "",
      red = "",
      fmask = ""
    )
  ))
  
  sf_items <- bind_cols(
    sf_items,
    as.data.frame(asset_urls)
  )
  
  # Retain scenes with all required bands
  sf_items <- sf_items %>%
    filter(
      !is.na(red),
      !is.na(nir),
      !is.na(blue),
      !is.na(fmask),
      red != "NULL",
      nir != "NULL",
      blue != "NULL",
      fmask != "NULL"
    ) %>%
    arrange(datetime)
  
  if (nrow(sf_items) == 0) {
    stop("No valid HLS scenes with all required bands were found.")
  }
  
  #### CONFIGURE GDAL ####
  
  terra::setGDALconfig(
    "GDAL_HTTP_COOKIEFILE",
    value = ".rcookies"
  )
  
  terra::setGDALconfig(
    "GDAL_HTTP_COOKIEJAR",
    value = ".rcookies"
  )
  
  terra::setGDALconfig(
    "GDAL_DISABLE_READDIR_ON_OPEN",
    value = "EMPTY_DIR"
  )
  
  terra::setGDALconfig(
    "CPL_VSIL_CURL_ALLOWED_EXTENSIONS",
    value = "TIF"
  )
  
  #### PROCESS INDIVIDUAL SCENES ####
  
  process_scene <- function(i) {
    
    scene_date <- sf_items$datetime[i]
    scene_id <- sf_items$granule[i]
    
    # Retry failed scenes up to three times
    for (attempt in seq_len(3)) {
      
      result <- tryCatch({
        
        # Open individual bands
        red <- open_hls(sf_items$red[i], roi = roi)
        nir <- open_hls(sf_items$nir[i], roi = roi)
        blue <- open_hls(sf_items$blue[i], roi = roi)
        
        fmask <- open_hls(
          sf_items$fmask[i],
          roi = roi,
          is_fmask = TRUE
        )
        
        # Calculate EVI
        evi <- calculate_EVI(nir, red, blue)
        
        # Create quality mask
        qmask <- build_mask(
          fmask,
          selected_bit_nums = c(1, 2, 3, 4, 5)
        )
        
        # Apply quality mask
        evi_masked <- terra::mask(
          evi,
          qmask,
          maskvalue = TRUE,
          updatevalue = NA
        )
        
        # Calculate mean EVI
        evi_mean <- terra::global(
          evi_masked,
          "mean",
          na.rm = TRUE
        )[1, 1]
        
        tibble(
          Date = lubridate::ymd_hms(scene_date),
          evi = as.numeric(evi_mean),
          img_doy = lubridate::yday(
            lubridate::ymd_hms(scene_date)
          )
        )
        
      }, error = function(e) e)
      
      # Return successful result
      if (!inherits(result, "error")) {
        return(result)
      }
      
      # Retry after a short delay
      if (attempt < 3) {
        
        message(
          "Retry ", attempt, " for ", scene_id,
          ": ", conditionMessage(result)
        )
        
        Sys.sleep(2 ^ attempt)
      }
    }
    
    # Report scenes that failed all attempts
    warning(
      "Skipping scene ", scene_id,
      " after 3 attempts: ",
      conditionMessage(result),
      call. = FALSE
    )
    
    return(NULL)
  }
  
  #### CALCULATE EVI ####
  
  evi_data <- purrr::map_dfr(
    seq_len(nrow(sf_items)),
    process_scene
  )
  
  if (nrow(evi_data) == 0) {
    stop("All HLS scenes failed during processing.")
  }
  
  return(evi_data)
}

#' Extract asset urls
#' 
#' @description
#' Define a function to extract asset urls for selected bands
#' This also includes a check to ensure the correct bands are extracted
#' depending on the collection (HLSL30 or HLSS30)
#'
#' @param feature feature from stac
#'
#' @returns URL for each asset
extract_asset_urls <- function(feature) {
  
  if (feature$collection == "HLSS30_2.0") {
    bands <- c(
      blue = "B02",
      nir = "B8A",
      red = "B04",
      fmask = "Fmask"
    )
  } else if (feature$collection == "HLSL30_2.0") {
    bands <- c(
      blue = "B02",
      nir = "B05",
      red = "B04",
      fmask = "Fmask"
    )
  }
  
  vapply(bands, function(band) {
    
    asset <- feature$assets[[band]]
    
    if (is.null(asset)) {
      return(NA_character_)
    }
    
    asset$href
    
  }, character(1))
}

#' Open HLS
#' 
#' @description
#' This function reads an HLS scene from a URL, applies the scale factor if 
#' necessary, and optionally crops and
#' masks the scene based on a polygon. It requries the above GDAL configurations 
#' and a .netrc file. A .netrc can be created by running 
#' `earthdatalogin::edl_netrc()`.
#'
#' @param url URL of scene
#' @param roi region of interest
#' @param is_fmask Whether the raster is an fmask quality layer
#'
#' @returns raster of the specified scene
#' 
open_hls <- function(url, roi = NULL, is_fmask = FALSE) {
  
  # Return NULL if no URL is available
  if (is.null(url) || is.na(url)) {
    return(NULL)
  }
  
  # Add VSICURL prefix for remote access
  url <- paste0("/vsicurl/", url)
  
  # Open raster
  r <- terra::rast(url)
  
  # Apply scale factor to HLS reflectance bands
  # Fmask is an integer quality layer and should not be scaled
  meta <- terra::describe(url)
  will_autoscale <- any(grepl("Scale:", meta))
  
  if (!will_autoscale && !is_fmask) {
    r <- r * 0.0001
  }
  
  # Crop and mask to ROI
  if (!is.null(roi)) {
    roi_reproj <- terra::project(roi, terra::crs(r))
    r <- terra::crop(r, roi_reproj)
    r <- terra::mask(r, roi_reproj)
  }
  
  return(r)
}

#' Calculate EVI
#'
#' @param nir NIR value
#' @param red Red value
#' @param blue Blue value
#'
#' @returns Calculated EVI
#'
calculate_EVI <- function(nir, red, blue){
  evi <- 2.5 * (nir - red) / (nir + 6 * red - 7.5 * blue + 1.0)
  return(evi)
}

#' FMASK filter
#'
#' @param fmask fmask values
#' @param selected_bit_nums selected bit numbers
#'
#' @returns mask

build_mask <- function(fmask, selected_bit_nums){
  # Create a mask of all zeros
  mask <- terra::rast(fmask, vals=0)
  for (b in selected_bit_nums){
    # Apply Bitwise AND to fmask values and selected bit numbers
    mask_temp <- terra::app(fmask, function(x) bitwAnd(x, bitwShiftL(1,b)) >0)
    # Update Mask to maintain only 1 layer with bitwise OR
    mask <- mask | mask_temp
  }
  return(mask)
}