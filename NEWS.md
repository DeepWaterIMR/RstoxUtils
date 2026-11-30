# RstoxUtils 0.6.1

2026-11-30 `downloadLandings()`, `extractERS()`, `extractLogbook()` and `readSluttseddelXLS()` failed with "object 'FDIRcodes' not found" when called as `RstoxUtils::f()` without attaching the package (#1); they now read the code lists through an internal accessor. `extractERS()` returns `NA` instead of 0 for a missing sea depth and warns when a file has no depths at all: FDIR's open ERS files from 2024 onward (as published in 2026) report depth 0 for every haul. First tests (testthat): no package function uses a bundled dataset as a free variable, and `downloadERS()` handles a new year in an empty folder with every `overwrite` mode (#2, fixed in 0.5.4).

# RstoxUtils 0.6.0

2026-11-30 Minor release collecting the 0.5.4 bug fixes from the Fiskwise ecosystem review and the 0.5.5 version-hook update.

# RstoxUtils 0.5.4

2026-11-27 Bug fixes found in the Fiskwise ecosystem review. `readSluttseddelXLS()` returned the factor level index as `sub_area`; it now returns the integer location code, as `downloadLandings()` does, so the pre-2005 and API series can be spliced by area. `extractERS(method = "average")` returned the start position and depth instead of the mean of start and end. `downloadERS()` failed with "differing number of rows" after the first year when files were missing from `dest`. `downloadLandings(returned_data = "summary")` returned a list of columns instead of a data frame, and one failed year emptied the whole result.

# RstoxUtils 0.5.3

2026-11-12 `processBioticFile()` rounds the length unit conversion (`round(length * 100, 6)`) so floating-point error (0.57 * 100 = 56.999...) does not move lengths to the centimetre below when binned.

# RstoxUtils 0.5.2

2026-11-04 New `match_spd_biotic()` and `drop_spd_duplicates()` find and remove legacy SPD hauls that were later entered into Biotic under other serial numbers and cruise series (matched by position and start time), keeping the Biotic copy with the SPD cruise series. Ported from the redfish survey-index compilation.

# RstoxUtils 0.5.0

2026-05-19 Bug fixes, consistency checks and documentation improvement using Claude. RstoxUtils now sources the prepare* functions from [BioticExplorerServer](https://github.com/DeepWaterIMR/BioticExplorerServer). These changes may have broken some dependencies and hence a new major version number. 

# RstoxUtils 0.4.0

2025-09-12 Major update. Added ERS functions and webpage. Moved the package under DeepWaterIMR. Cleaned the package and tested all functions. 

# RstoxUtils 0.3.0

2021-10-11 Strata making scripts moved to a [separate package](https://github.com/DeepWaterIMR/RstoxStrata). 

# RstoxUtils 0.2.0

2020-05-19 Added logbook data extraction.

# RstoxUtils 0.1.0

2019-12-16 The first version of the package online. Bugged as life, but available. Please excuse me for not having double-checked all references to other people's work. The references will come in future releases. 
