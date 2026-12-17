# Fisheries data stewardship

Code for the paper "Practical Data Stewardship for Fisheries: Lessons from Salmon".

## Case study checks

`case-study-checks.R` compares public versions of the Sockeye Salmon productivity dataset and prints the results of six checks. It needs an internet connection to download about 24 MB to a temporary folder.

Use R 4.1 or newer. Install the five tidyverse packages below in the R console. The checks use dplyr 1.1.1 or newer to catch unexpected duplicate matches.

```r
install.packages(c("dplyr", "purrr", "readr", "stringr", "tidyr"))
```

From the repository folder, run the script in a terminal.

```sh
Rscript case-study-checks.R
```

In RStudio, open `case-study-checks.R` and click **Source** to run all six checks. To work line by line, run the definitions first, then call `run_case_study_checks(data_dir = tempdir())`. The script reuses files in that folder for the rest of the R session.

## Data sources

The script uses the following public files. The DFO portal provides the current copy of the 2015 database, so a later revision could change the results.

- [July 2019 brood table and stock list](https://doi.org/10.5063/F1891459) from the Knowledge Network for Biocomplexity (KNB)
- [2015 spawner and recruit database](https://open.canada.ca/data/en/dataset/3d659575-4125-44b4-8d8f-c050d6624758) from Fisheries and Oceans Canada (DFO), compiled by Ogden et al. (2015)
- [Northeast Pacific salmon spawner-recruitment repository](https://github.com/Pacific-salmon-assess/Northeast-Pacific-salmon-spawner-recruitment-repository), including the first data commit of August 18, 2023, and the compiled data and stock list of August 27, 2026
- [Code and data archive for Connors et al. (2020)](https://doi.org/10.5281/zenodo.3813107) on Zenodo

## License

The code is under the MIT License (see `LICENSE`). The data stay with their publishers, under their own terms.
