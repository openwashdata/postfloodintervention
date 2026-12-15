# postfloodintervention 0.2.0

* The dataset is built from a new raw file and has 257 rows instead of 308.
* The columns `submitted_on`, `water_point_name` and `photo_condition_water_point` are removed. The new column `waterpoint_id` identifies the water point.
* `date_of_sample` is written as dd/mm/yyyy.
* The descriptions of `waterpoint_id`, `latitude` and `longitude` in the dictionary are corrected. They were shifted by one row.
* CITATION.cff and inst/CITATION carry the Zenodo concept DOI and declare the work as a dataset; DESCRIPTION has keywords and the coverage.

# postfloodintervention 0.1.1

* Fix release on GitHub and first Zenodo record (2025-07-08).

# postfloodintervention 0.1.0 (2025-07-08)

* Initial release to GitHub
* Added core data processing pipeline (#3)
* Enhanced documentation with proper README and function documentation (#4)
* Added CI/CD workflows with R CMD check (#5)
* Fixed data quality issues including removal of unusually low pH values (#5)
* Implemented standard openwashdata package structure
* Added CSV and XLSX export formats in inst/extdata/
