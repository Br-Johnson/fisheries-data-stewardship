# Case study checks for "Practical Data Stewardship for Fisheries: Lessons
# from Salmon". Each check compares public Sockeye Salmon records and prints
# the results used in the paper.
#
# Run Rscript case-study-checks.R in a terminal. In RStudio, use Source or
# run the definitions in order, then run the final call to
# run_case_study_checks(data_dir = tempdir()). Only that call downloads data.
#
# See README.md for the five packages to install. Use R 4.1 or newer and
# dplyr 1.1.1 or newer so that joins can check for duplicate matches.

library(dplyr, warn.conflicts = FALSE) # filter, join and summarise tables
library(purrr) # repeat one step over many files or columns
library(readr) # read CSV files
library(stringr) # work with text
library(tidyr) # reshape tables between wide and long

# Sources ----------------------------------------------------------------------
# KNB and Zenodo identify particular files or releases. The GitHub URLs name
# specific commits. DFO's portal serves its current copy of the 2015 database,
# so a revision there could change the results.

dataone <- "https://cn.dataone.org/cn/v2/resolve/urn:uuid:"
github <- str_c(
  "https://raw.githubusercontent.com/Pacific-salmon-assess/",
  "Northeast-Pacific-salmon-spawner-recruitment-repository/"
)
sources <- c(
  # July 2019 brood table and stock list from the Knowledge Network for
  # Biocomplexity (KNB), https://doi.org/10.5063/F1891459
  knb = str_c(dataone, "8371e85b-b693-4f22-9454-714ee17056f7"),
  knb_stocks = str_c(dataone, "178c61cc-6119-42c2-9387-5b0b602324d4"),
  # Fisheries and Oceans Canada (DFO), Ogden et al. (2015)
  # https://open.canada.ca/data/en/dataset/3d659575-4125-44b4-8d8f-c050d6624758
  dfo = str_c(
    "https://api-proxy.edh-cde.dfo-mpo.gc.ca/catalogue/records/",
    "3d659575-4125-44b4-8d8f-c050d6624758/attachments/Salmon_RS_Database.csv"
  ),
  # DFO's GitHub repository: its first data commit (August 18, 2023) ...
  github_2023 = str_c(
    github, "ad2de50d37a92c7a0403ac2245e67295598b9072/",
    "data/raw%20data/sockeye/sockeye_data.csv"
  ),
  # ... and the output and stock list that it published on August 27, 2026
  github_2026 = str_c(
    github, "2cacba409fcdda78018709134270b3509cc9dd36/",
    "data/filtered%20datasets/salmon_productivity_compilation2026-08-27.csv"
  ),
  github_2026_stocks = str_c(
    github, "2cacba409fcdda78018709134270b3509cc9dd36/",
    "data/filtered%20datasets/stock_info2026-08-27.csv"
  ),
  # Connors et al. (2020), code and data archive V1.0.0 on Zenodo
  # (https://doi.org/10.5281/zenodo.3813107)
  connors = str_c(
    "https://zenodo.org/api/records/3813107/files/brendanmichaelconnors/",
    "sockeye-climate-competition-V1.0.0.zip/content"
  )
)

# Helpers ----------------------------------------------------------------------

# Download each source into `data_dir`, unless it is already there, and return
# the file paths with the same names as `sources`.
download_sources <- function(data_dir) {
  if (!dir.exists(data_dir) && !dir.create(data_dir, recursive = TRUE)) {
    stop("Could not create the download folder: ", data_dir)
  }
  # The Zenodo archive is about 19 MB. R gives up after 60 seconds by default,
  # which is too short on a slow connection. on.exit() puts your own setting
  # back when this function ends.
  old_options <- options(timeout = max(600, getOption("timeout")))
  on.exit(options(old_options))

  files <- file.path(data_dir, names(sources)) |> set_names(names(sources))
  to_download <- files[!file.exists(files)]
  walk2(sources[names(to_download)], to_download, \(url, file) {
    # Download under a temporary name and rename at the end. An interrupted
    # download then never looks like a complete file on the next run.
    part <- tempfile(tmpdir = data_dir, fileext = ".part")
    on.exit(unlink(part))
    status <- download.file(url, part, mode = "wb", quiet = TRUE)
    if (status != 0 || !file.rename(part, file)) {
      stop("Could not save the download to ", file)
    }
  })
  files
}

# Read every cell as text. Otherwise the reader might turn "1.0" into "1"
# and hide a difference in the original files. Check 1 also keeps the literal
# string "NA" distinct from an empty cell. Later checks convert only the
# columns used in calculations.
#
# The source tables contain accented characters and some unnamed columns.
# Read the files as Latin-1 and give unnamed columns unique placeholders.
read_text_csv <- function(path, na = "NA") {
  read_csv(
    path,
    col_types = cols(.default = col_character()),
    na = na,
    locale = locale(encoding = "latin1"),
    trim_ws = FALSE,
    name_repair = "unique_quiet",
    progress = FALSE
  )
}

# Some counts have thousands separators. Treat blanks and "NA" as missing
# and let readr warn if it encounters another nonnumeric value.
number <- function(x) {
  parse_double(str_remove_all(x, ","), na = c("", "NA"))
}

# Some files report fractional estimates and others report whole fish.
# We allow a difference of one fish to accommodate rounding. If either
# count is missing, we cannot establish agreement.
within_one <- function(a, b) {
  !is.na(a) & !is.na(b) & abs(a - b) <= 1
}

# Print one line of the report: a label padded to a fixed width, then the value.
report_line <- function(text, value) {
  cat(str_pad(text, width = 66, side = "right"), value, "\n")
}

# Print a heading with a line of dashes under it.
report_heading <- function(...) {
  text <- str_c(..., sep = " ")
  cat("\n", text, "\n", str_dup("-", str_length(text)), "\n", sep = "")
}

# Checks 4 to 6 use DFO's Sockeye Salmon records. The Year column refers to
# brood year for the spawner and recruit series we compare. For returns it
# refers to the year the adults came back. We do not compare return counts.
# In dplyr steps, .data$ identifies a column of the current table.
read_dfo_sockeye <- function(path) {
  read_text_csv(path) |>
    filter(.data$Species == "Sockeye") |>
    mutate(
      unit = .data$`CU or PFMA or aggregate`,
      brood_year = as.integer(.data$Year)
    )
}

# 1. GitHub repository, first commit, against the KNB file --------------------
# Did the first GitHub table contain the same values as the July 2019 KNB
# file? Compare the text so even a change in how a number is written counts.

check_github_2023 <- function(knb, github_2023) {
  report_heading(
    "1. DFO's GitHub repository on August 18, 2023,",
    "against the KNB file of July 2019"
  )
  report_line(
    "Rows and columns in the KNB file",
    str_c(dim(knb), collapse = " x ")
  )
  report_line(
    "Rows and columns in the GitHub file",
    str_c(dim(github_2023), collapse = " x ")
  )
  # A positional comparison requires the same number of rows and columns.
  if (!identical(dim(knb), dim(github_2023))) {
    stop("The KNB and GitHub tables have different dimensions.")
  }

  renamed <- names(knb) != names(github_2023)
  report_line(
    "Column names that differ",
    str_c(
      names(knb)[renamed], " -> ", names(github_2023)[renamed],
      collapse = "; "
    )
  )

  # Compare by position, not by column name, because two columns were renamed.
  # For each pair of columns, count the cells whose text differs, then add up.
  cells_that_differ <- map2_int(knb, github_2023, \(a, b) sum(a != b)) |> sum()
  report_line("Cells whose text differs", cells_that_differ)
}

# 2. Connors et al. (2020) archive against the KNB file -----------------------
# Did Connors et al. archive the same table? Compare the lines, including
# the header, so this check also picks up differences in the CSV formatting.

check_connors_archive <- function(knb_file, connors_zip) {
  report_heading(
    "2. The Connors et al. (2020) archive against the",
    "KNB file of July 2019"
  )
  # Find the brood table among the files in the zip archive, and read it
  # straight from the archive.
  inside <- unzip(connors_zip, list = TRUE)$Name |>
    str_subset("(^|/)raw_brood_table_2019_07_16\\.csv$")
  if (length(inside) != 1L) {
    stop("Expected one July 2019 brood table in the Connors archive.")
  }
  archived <- read_lines(unz(connors_zip, inside))
  original <- read_lines(knb_file)

  report_line("File in the archive", inside)
  report_line(
    "Lines in each file",
    str_c(length(original), length(archived), sep = " ")
  )
  if (length(original) != length(archived)) {
    stop("The KNB and archived tables have different line counts.")
  }
  # Windows and Unix mark the end of a line differently (Windows adds a
  # carriage return, "\r"). That is not a change to the data, so remove it
  # before comparing.
  report_line(
    "Lines that differ (line endings ignored)",
    sum(str_remove(original, "\r$") != str_remove(archived, "\r$"))
  )
}

# 3. GitHub output of August 2026 against the KNB file ------------------------
# Which stocks still have the KNB values in the August 2026 compilation?
# For each stock, compare spawners and recruits in every shared brood year.

check_github_2026 <- function(knb, output, output_stocks) {
  report_heading(
    "3. DFO's GitHub output of August 27, 2026,",
    "against the KNB file of July 2019"
  )

  # The output holds several species and writes a stock as "Name-Species".
  # Keep Sockeye Salmon and drop the species from the name.
  sockeye <- output |>
    filter(.data$species == "Sockeye") |>
    transmute(
      name = str_remove(.data$stock, "-Sockeye$"),
      brood_year = as.integer(.data$broodyear),
      spawners = number(.data$spawners),
      recruits = number(.data$recruits)
    )

  # Ten stocks have a different name in the output. Without this table we
  # would count them as dropped, when they were only renamed.
  renamed <- tribble(
    ~Stock, ~name,
    "Bear", "Bear Lake",
    "Black Lake", "Chignik Early",
    "Chignik Lake", "Chignik Late",
    "Early Karluk", "Karluk Early",
    "Late Karluk", "Karluk Late",
    "Early Upper Station", "Upper Station Early",
    "Late Upper Station", "Upper Station Late",
    "Fennell", "North Barriere",
    "Nass (Meziadin)", "Meziadin",
    "Nelson", "Nelson River"
  )
  knb_named <- knb |>
    left_join(renamed, by = "Stock", relationship = "many-to-one") |>
    transmute(
      Stock = .data$Stock,
      # Use the output's name where there is one, and KNB's own name otherwise.
      name = coalesce(.data$name, .data$Stock),
      brood_year = as.integer(.data$BroodYear),
      knb_spawners = number(.data$TotalEscapement),
      knb_recruits = number(.data$TotalRecruits)
    )

  # Gates has two KNB rows in some years. Each can match at most one row
  # in the compilation. Keep both here to check what survived in the output.
  # Check 4 selects a single row for a different purpose.
  shared <- intersect(knb_named$name, sockeye$name) |> sort()
  matched <- knb_named |>
    inner_join(
      sockeye,
      by = c("name", "brood_year"),
      relationship = "many-to-one"
    )
  if (!setequal(shared, matched$name)) {
    stop("At least one shared stock has no brood years in common.")
  }

  # A stock is unchanged only if both counts agree in every shared year.
  # A missing count prevents us from confirming a match.
  unchanged <- matched |>
    group_by(.data$name) |>
    summarise(
      agrees = all(
        within_one(.data$knb_spawners, .data$spawners) &
          within_one(.data$knb_recruits, .data$recruits)
      ),
      .groups = "drop"
    ) |>
    filter(.data$agrees) |>
    pull("name") |>
    sort()

  report_line("Sockeye Salmon stocks in the output", n_distinct(sockeye$name))
  report_line("KNB stocks in the output", length(shared))
  report_line(
    "KNB stocks not in the output",
    knb_named |>
      filter(!.data$name %in% shared) |>
      distinct(.data$Stock) |>
      pull("Stock") |>
      str_flatten(", ")
  )
  report_line(
    "Stocks whose values all still equal KNB's (within one fish)",
    length(unchanged)
  )
  report_line("They are", str_flatten(unchanged, ", "))

  # For the stocks whose values changed, where does the output say the new
  # values came from? Its stock list gives a source for each stock. We shorten
  # long sources to 60 characters to keep the report readable.
  stock_sources <- output_stocks |>
    filter(.data$species == "Sockeye") |>
    transmute(
      name = str_remove(.data$stock.name, "-Sockeye$"),
      source = .data$source
    )
  cat(
    "Source that the output's stock list gives for each of the other stocks:\n"
  )
  tibble(name = setdiff(shared, unchanged)) |>
    left_join(stock_sources, by = "name", relationship = "many-to-one") |>
    mutate(source = coalesce(str_sub(.data$source, 1, 60), "none given")) |>
    pull("source") |>
    table() |>
    print()
}

# 4. Fraser River stocks: KNB against DFO's 2015 database ---------------------
# How closely do the 17 Fraser River series match? A stock-year is one
# stock in one brood year. Compare the individual age classes separately
# from the totals because the sources can include different ages in a total.

check_fraser <- function(knb, dfo) {
  report_heading(
    "4. Fraser River stocks: the KNB file of July 2019",
    "against DFO's 2015 database"
  )

  # The two sources name the same fish differently: KNB by stock, DFO by
  # conservation unit and run timing. This table pairs each KNB stock with the
  # DFO series that holds the same fish.
  fraser_units <- tribble(
    ~Stock, ~unit,
    "Birkenhead", "Lillooet/Harrison_Late",
    "Bowron", "Bowron_Early Summer",
    "Chilko", "Chilko_Early Summer & Chilko_Summer",
    "Cultus", "Cultus_Late",
    "Early Stuart", "Takla/Trembleur_Early Stuart",
    "Fennell", "North Barriere_Early Summer",
    "Gates", "Anderson/Seton_Early Summer",
    "Harrison", "Harrison River (River-Type)",
    "Late Shuswap", "Shuswap Complex_Late",
    "Late Stuart", "Takla/Trembleur/Stuart_Summer",
    "Nadina", "Nadina-Francois-Early Summer",
    "Pitt", "Pitt_Early Summer",
    "Portage", "Seton-Late",
    "Quesnel", "Quesnel_Summer",
    "Raft", "Kamloops_Early Summer",
    "Stellako", "Francois/Fraser_Summer",
    "Weaver", "Harrison-upstream migrating_Late"
  )
  # The age classes that both sources have a column for. An age such as 1.2
  # means one winter in fresh water and two winters at sea. KNB names the
  # columns R0.1, R0.2, ...; DFO names them NRec0.1, NRec0.2, ...
  ages <- c(
    "0.1", "0.2", "0.3", "0.4", "0.5",
    "1.1", "1.2", "1.3", "1.4",
    "2.1", "2.2", "2.3", "2.4"
  )

  fraser <- knb |>
    inner_join(fraser_units, by = "Stock", relationship = "many-to-one") |>
    mutate(brood_year = as.integer(.data$BroodYear)) |>
    # Gates has a second row for some brood years, with UseFlag 0 and no
    # recruits. Keep the other one: sort the row with the higher UseFlag first,
    # then keep the first row of each stock and brood year.
    arrange(desc(number(.data$UseFlag))) |>
    distinct(.data$Stock, .data$brood_year, .keep_all = TRUE)

  # One row per stock and brood year that both sources hold. "one-to-one" makes
  # R stop with an error if either side has two rows for the same stock-year,
  # because that would count a stock-year twice.
  both <- fraser |>
    inner_join(dfo, by = c("unit", "brood_year"), relationship = "one-to-one")

  totals <- both |>
    transmute(
      unit = .data$unit,
      brood_year = .data$brood_year,
      knb_total = number(.data$TotalRecruits),
      dfo_total = number(.data$NTotRec),
      both_recruits = !is.na(.data$knb_total) & !is.na(.data$dfo_total),
      totals_agree = within_one(.data$knb_total, .data$dfo_total),
      knb_escapement = number(.data$TotalEscapement),
      dfo_female_spawners = number(.data$EFS)
    )

  # Pair the two counts for each age class. For example, R1.2 and NRec1.2
  # become columns R and NRec on the row for age 1.2. The .value marker
  # tells pivot_longer() to use the prefix as the new column name.
  #
  # A conflict requires positive counts in both sources. An empty cell
  # or a zero gives us no pair of fish counts to compare for that age.
  age_conflicts <- both |>
    select(
      "unit", "brood_year",
      all_of(str_c("R", ages)), all_of(str_c("NRec", ages))
    ) |>
    pivot_longer(
      -c("unit", "brood_year"),
      names_to = c(".value", "age"),
      names_pattern = "^(R|NRec)(.+)$",
      values_transform = number
    ) |>
    filter(
      .data$R > 0, .data$NRec > 0,
      !within_one(.data$R, .data$NRec)
    ) |>
    distinct(.data$unit, .data$brood_year)

  with_both_totals <- totals |> filter(.data$both_recruits)
  report_line(
    "Stock-years with a recruit total in both",
    nrow(with_both_totals)
  )
  report_line(
    "... where every age class that both report agrees",
    # anti_join() keeps the stock-years that have no age class in conflict.
    with_both_totals |>
      anti_join(age_conflicts, by = c("unit", "brood_year")) |>
      nrow()
  )
  report_line(
    "... where recruit totals agree within one fish",
    sum(totals$totals_agree)
  )

  # How big are the differences in the stock-years whose totals do not agree?
  # We express each difference as a percentage of DFO's total, so that large
  # and small stocks are comparable, and we give each stock-year equal weight.
  # A few very large percentages pull the mean upward. The median and
  # quartiles describe the middle of the distribution.
  different <- with_both_totals |> filter(!.data$totals_agree)
  report_line(
    "... where recruit totals differ by more than one fish",
    nrow(different)
  )
  # Stop here, with a clear message, if the summary below would be meaningless.
  if (nrow(different) == 0) {
    stop("No recruit totals differ by more than one fish.")
  }
  if (any(different$dfo_total <= 0)) {
    stop("A percentage difference requires a positive DFO total.")
  }
  pct_diff <- different |>
    mutate(
      pct = 100 * abs(.data$knb_total - .data$dfo_total) / .data$dfo_total
    ) |>
    pull("pct")
  # Subtract the unrounded quartiles to get the interquartile range in
  # percentage points. Round only when printing the report.
  quartiles <- quantile(pct_diff, c(0.25, 0.5, 0.75), names = FALSE)
  report_line(
    "Median absolute difference for those stock-years (% of DFO total)",
    round(quartiles[2], 1)
  )
  report_line(
    "25th to 75th percentile (% of DFO total)",
    sprintf("%.1f to %.1f", quartiles[1], quartiles[3])
  )
  report_line(
    "Interquartile range (percentage points)",
    round(quartiles[3] - quartiles[1], 1)
  )

  # Spawners. KNB's column is called TotalEscapement. Here we test whether its
  # values equal DFO's effective female spawners (EFS), which is a different
  # quantity from all spawners.
  report_line(
    "Stock-years with KNB escapement and DFO effective female spawners",
    sum(!is.na(totals$knb_escapement) & !is.na(totals$dfo_female_spawners))
  )
  report_line(
    "... where the two are equal",
    sum(within_one(totals$knb_escapement, totals$dfo_female_spawners))
  )
}

# 5. Harrison River in DFO's 2015 database ------------------------------------
# Does the reported Harrison River total agree with the sum of ages 0.1
# and 0.2 alone? Compare it with that sum, then calculate the share of
# four-year-olds (age 0.3) among all three ages. The file does not tell us
# why the reported total excludes that age.

check_harrison <- function(dfo) {
  report_heading("5. Harrison River Sockeye Salmon in DFO's 2015 database")
  harrison <- dfo |>
    filter(.data$unit == "Harrison River (River-Type)") |>
    transmute(
      total = number(.data$NTotRec),
      age_0_1 = number(.data$NRec0.1),
      age_0_2 = number(.data$NRec0.2),
      age_0_3 = number(.data$NRec0.3),
      # Age 0.3 as a share of the recruits of all three ages.
      share = .data$age_0_3 / (.data$age_0_1 + .data$age_0_2 + .data$age_0_3)
    ) |>
    # Keep the brood years for which DFO gives a recruit total.
    filter(!is.na(.data$total))

  report_line("Brood years with a recruit total", nrow(harrison))
  report_line(
    "... where the total equals ages 0.1 + 0.2 only",
    sum(within_one(harrison$total, harrison$age_0_1 + harrison$age_0_2))
  )
  report_line(
    "Median share of age 0.3 (four-year-old) recruits, percent",
    round(100 * median(harrison$share))
  )
  report_line(
    "Years where age 0.3 is more than half of the recruits",
    sum(harrison$share > 0.5)
  )
}

# 6. Other British Columbia stocks in the KNB stock list ----------------------
# Which records from outside the Fraser River reached the KNB brood table?
# The stock list gives the date and source of each delivery. A note of
# "assumed fixed age" indicates that the same age proportions were used
# each year. These records can appear in the list without contributing
# any rows to the brood table.

check_other_bc_stocks <- function(knb, knb_stocks, dfo) {
  report_heading(
    "6. British Columbia stocks outside the Fraser",
    "River in the KNB stock list"
  )
  received <- knb_stocks |>
    # The stock list writes dates as month/day/two-digit year.
    filter(
      .data$Date.data.obtained == "9/1/17",
      number(.data$Source.ID) %in% 8:10
    ) |>
    # Use the comment field even if someone reorders the columns.
    rename(comment = "Comment..we.will.update.this.later.")

  report_line(
    "Stocks received on 2017-09-01 from sources 8 to 10",
    nrow(received)
  )
  report_line(
    "... marked 'assumed fixed age'",
    # filter() drops a stock with no comment, so it is not counted.
    received |>
      filter(str_detect(.data$comment, fixed("assumed fixed age"))) |>
      nrow()
  )
  report_line(
    "... with rows in the KNB data file",
    received |>
      filter(.data$Stock.ID %in% knb$Stock.ID) |>
      pull("Stock") |>
      str_flatten(", ")
  )

  # Owikeno is in both the KNB data file and DFO's database. Pair the two by
  # brood year and test whether any values are the same.
  owikeno <- knb |>
    filter(.data$Stock == "Owikeno") |>
    mutate(brood_year = as.integer(.data$BroodYear)) |>
    inner_join(
      dfo |> filter(.data$unit == "Owikeno"),
      by = "brood_year",
      relationship = "one-to-one"
    )
  report_line(
    "Owikeno brood years in both KNB and DFO's database",
    nrow(owikeno)
  )
  report_line(
    "... with equal spawners",
    sum(within_one(number(owikeno$TotalEscapement), number(owikeno$Spawner)))
  )
  report_line(
    "... with equal recruit totals",
    sum(within_one(number(owikeno$TotalRecruits), number(owikeno$NTotRec)))
  )
}

# Run all six checks -----------------------------------------------------------
# `data_dir` is the folder that the downloads go to. The default is R's
# temporary folder, which R deletes when the session ends. To keep the files,
# name a folder: run_case_study_checks(data_dir = "case-study-data"). A file
# that is already there is not downloaded again.

run_case_study_checks <- function(data_dir = tempdir()) {
  files <- download_sources(data_dir)

  # The July 2019 KNB file anchors the comparisons. Read it with no
  # text treated as missing (`na = character()`), so that check 1 compares
  # exactly what each cell says.
  knb <- read_text_csv(files[["knb"]], na = character())
  dfo <- read_dfo_sockeye(files[["dfo"]])

  first <- read_text_csv(files[["github_2023"]], na = character())
  check_github_2023(knb, first)
  check_connors_archive(files[["knb"]], files[["connors"]])
  check_github_2026(
    knb,
    output = read_text_csv(files[["github_2026"]]),
    output_stocks = read_text_csv(files[["github_2026_stocks"]])
  )
  check_fraser(knb, dfo)
  check_harrison(dfo)
  check_other_bc_stocks(knb, read_text_csv(files[["knb_stocks"]]), dfo)

  invisible(NULL)
}

run_case_study_checks(data_dir = tempdir())
