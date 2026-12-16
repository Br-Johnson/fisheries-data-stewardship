# Fisheries data stewardship

Code for the paper "Practical Data Stewardship for Fisheries: Lessons from Salmon".

## Case study checks

`case-study-checks.R` compares the public versions of the Sockeye Salmon productivity dataset value by value and prints the numbers that the case study reports. It needs R, with base packages only, and an internet connection. It downloads about 22 MB.

```sh
Rscript case-study-checks.R
```

It reads one fixed version of each of these sources:

- Sockeye Salmon brood tables of July 2019 in the KNB Data Repository: <https://doi.org/10.5063/F1891459>
- Fisheries and Oceans Canada's 2015 spawner and recruit database (Ogden et al. 2015) on the Open Government Portal: <https://open.canada.ca/data/en/dataset/3d659575-4125-44b4-8d8f-c050d6624758>
- The first data commit (August 18, 2023) and the output of August 27, 2026 of the Northeast Pacific salmon spawner-recruitment repository: <https://github.com/Pacific-salmon-assess/Northeast-Pacific-salmon-spawner-recruitment-repository>
- The code and data archive of Connors et al. (2020) on Zenodo: <https://doi.org/10.5281/zenodo.3813107>

## License

The code is under the MIT License (see `LICENSE`). The data stay with their publishers, under their own terms.
