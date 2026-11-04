# COAST project repository

Shared repository for the COASTal Wetland Assessment of California (COAST) project, funded by the California Air Resources Board (CARB).

## Contact

Patty Oikawa ([patty.oikawa\@csueastbay.edu](mailto:patty.oikawa@csueastbay.edu))

Jim Holmquist ([HolmquistJ\@si.edu](mailto:HolmquistJ@si.edu))

Abby Lewis ([abigail.sl.lewis\@gmail.com](mailto:abigail.sl.lewis@gmail.com))

## Repository organization

-   **01a_Raw_data**: Data used in this project, as formatted by the original data providers. Several of the raw data files are too large to push to GitHub, as noted below. These data have been compiled and summarized in **01b_Compiled_data** for downstream analyses.
    -   `AmeriFlux` contains all AmeriFlux data, including BASE, FluxNet, metadata about each site, and additional FCH4 datasets. Several of these datasets are too large to push to GitHub.
    -   `CA_counties` contains shapefiles for counties of California.
    -   `HU_watersheds` contains nested watershed designations for the state of California from the Watershed Boundary Dataset (WBD).
    -   `Oikawa_et_al_2024` contains data from Oikawa et al. (2024; *JGR Biogeosciences*).
    -   `Wetland_parcels` contains data for wetland parcels from the National Wetlands Inventory (NWI).
-   **01b_Compiled_data**: Data compiled and formatted by our project team. These compiled datasets are created by the scripts in **02_Code**, using the raw data in **01a_Raw_data**.
-   **02_Code**: All analysis code for this project. Code is divided between project "Tasks," including literature review (T1) and model calibration (T3). Helper functions are in **02_Code/R**.
