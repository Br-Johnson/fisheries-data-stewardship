# Checks behind the case study in "Practical Data Stewardship for Fisheries:
# Lessons from Salmon". They compare the public versions of the Sockeye Salmon
# productivity dataset value by value and print the numbers that the paper reports.
#
# Run with:  Rscript case-study-checks.R
# Needs base R and an internet connection; it downloads about 22 MB.

# Sources ----------------------------------------------------------------------
# Each address points to one fixed version of a file, so the results do not change.

dataone <- "https://cn.dataone.org/cn/v2/resolve/urn:uuid:"
github <- paste0("https://raw.githubusercontent.com/Pacific-salmon-assess/",
                 "Northeast-Pacific-salmon-spawner-recruitment-repository/")
sources <- c(
  # KNB Data Repository, brood tables of July 2019 (https://doi.org/10.5063/F1891459):
  # the data file and the stock list
  knb = paste0(dataone, "8371e85b-b693-4f22-9454-714ee17056f7"),
  knb_stocks = paste0(dataone, "178c61cc-6119-42c2-9387-5b0b602324d4"),
  # DFO's 2015 database (Ogden et al. 2015) on the Open Government Portal
  # (https://open.canada.ca/data/en/dataset/3d659575-4125-44b4-8d8f-c050d6624758)
  dfo = paste0("https://api-proxy.edh-cde.dfo-mpo.gc.ca/catalogue/records/",
               "3d659575-4125-44b4-8d8f-c050d6624758/attachments/Salmon_RS_Database.csv"),
  # DFO's GitHub repository: its first data commit (August 18, 2023) ...
  github_2023 = paste0(github, "ad2de50d37a92c7a0403ac2245e67295598b9072/",
                       "data/raw%20data/sockeye/sockeye_data.csv"),
  # ... and the output and stock list that it published on August 27, 2026
  github_2026 = paste0(github, "2cacba409fcdda78018709134270b3509cc9dd36/",
                       "data/filtered%20datasets/salmon_productivity_compilation2026-08-27.csv"),
  github_2026_stocks = paste0(github, "2cacba409fcdda78018709134270b3509cc9dd36/",
                              "data/filtered%20datasets/stock_info2026-08-27.csv"),
  # Connors et al. (2020), code and data archive V1.0.0 on Zenodo
  # (https://doi.org/10.5281/zenodo.3813107)
  connors = paste0("https://zenodo.org/api/records/3813107/files/brendanmichaelconnors/",
                   "sockeye-climate-competition-V1.0.0.zip/content")
)

options(timeout = 600)
files <- file.path(tempdir(), names(sources))
names(files) <- names(sources)
for (s in names(sources)) {
  if (!file.exists(files[[s]])) download.file(sources[[s]], files[[s]], mode = "wb", quiet = TRUE)
}

read_csv_file <- function(path, ...) {
  read.csv(path, check.names = FALSE, stringsAsFactors = FALSE, fileEncoding = "latin1", ...)
}
number <- function(x) suppressWarnings(as.numeric(gsub(",", "", x)))
within_one <- function(a, b) !is.na(a) & !is.na(b) & abs(a - b) <= 1
show <- function(text, value) cat(formatC(text, width = -66), value, "\n")
heading <- function(text) cat("\n", text, "\n", strrep("-", nchar(text)), "\n", sep = "")

knb <- read_csv_file(files[["knb"]], colClasses = "character", na.strings = character(0))

# 1. GitHub repository, first commit, against the KNB file ----------------------

heading("1. DFO's GitHub repository on August 18, 2023, against the KNB file of July 2019")
first <- read_csv_file(files[["github_2023"]], colClasses = "character", na.strings = character(0))
show("Rows and columns in the KNB file", paste(dim(knb), collapse = " x "))
show("Rows and columns in the GitHub file", paste(dim(first), collapse = " x "))
show("Column names that differ", paste(names(knb)[names(knb) != names(first)], "->",
                                       names(first)[names(knb) != names(first)], collapse = "; "))
show("Cells whose text differs", sum(as.matrix(knb) != as.matrix(first)))

# 2. Connors et al. (2020) archive against the KNB file -------------------------

heading("2. The Connors et al. (2020) archive against the KNB file of July 2019")
inside <- grep("raw_brood_table_2019_07_16.csv$", unzip(files[["connors"]], list = TRUE)$Name, value = TRUE)
archived <- readLines(unz(files[["connors"]], inside), warn = FALSE)
original <- readLines(files[["knb"]], warn = FALSE)
show("File in the archive", inside)
show("Lines in each file", paste(length(original), length(archived)))
show("Lines that differ (line endings ignored)", sum(sub("\r$", "", original) != sub("\r$", "", archived)))

# 3. GitHub output of August 2026 against the KNB file ---------------------------

heading("3. DFO's GitHub output of August 27, 2026, against the KNB file of July 2019")
output <- read_csv_file(files[["github_2026"]])
output <- output[output$species == "Sockeye", ]
output$name <- sub("-Sockeye$", "", output$stock)
output_stocks <- read_csv_file(files[["github_2026_stocks"]])
output_source <- setNames(output_stocks$source, sub("-Sockeye$", "", output_stocks$stock.name))
# Stocks that the output names differently
renamed <- c("Bear" = "Bear Lake", "Black Lake" = "Chignik Early", "Chignik Lake" = "Chignik Late",
             "Early Karluk" = "Karluk Early", "Late Karluk" = "Karluk Late",
             "Early Upper Station" = "Upper Station Early", "Late Upper Station" = "Upper Station Late",
             "Fennell" = "North Barriere", "Nass (Meziadin)" = "Meziadin", "Nelson" = "Nelson River")
knb$name <- ifelse(knb$Stock %in% names(renamed), renamed[knb$Stock], knb$Stock)
shared <- sort(intersect(unique(knb$name), unique(output$name)))
unchanged <- vapply(shared, function(s) {
  a <- knb[knb$name == s, ]
  b <- output[output$name == s, ]
  m <- merge(a, b, by.x = "BroodYear", by.y = "broodyear")
  all(within_one(number(m$TotalEscapement), m$spawners) & within_one(number(m$TotalRecruits), m$recruits))
}, logical(1))
show("Sockeye Salmon stocks in the output", length(unique(output$name)))
show("KNB stocks in the output", length(shared))
show("KNB stocks not in the output", paste(unique(knb$Stock[!knb$name %in% shared]), collapse = ", "))
show("Stocks whose values all still equal KNB's (within one fish)", sum(unchanged))
show("They are", paste(shared[unchanged], collapse = ", "))
cat("Source that the output's stock list gives for each of the other stocks:\n")
print(table(ifelse(is.na(output_source[shared[!unchanged]]), "none given",
                   substr(output_source[shared[!unchanged]], 1, 60))))

# 4. Fraser River stocks: KNB against DFO's 2015 database -------------------------

heading("4. Fraser River stocks: the KNB file of July 2019 against DFO's 2015 database")
dfo <- read_csv_file(files[["dfo"]])
dfo <- dfo[dfo$Species == "Sockeye", names(dfo) != ""]
dfo$unit <- dfo[["CU or PFMA or aggregate"]]
# Each KNB stock and the DFO series that holds the same fish
pairs <- c("Birkenhead" = "Lillooet/Harrison_Late", "Bowron" = "Bowron_Early Summer",
           "Chilko" = "Chilko_Early Summer & Chilko_Summer", "Cultus" = "Cultus_Late",
           "Early Stuart" = "Takla/Trembleur_Early Stuart", "Fennell" = "North Barriere_Early Summer",
           "Gates" = "Anderson/Seton_Early Summer", "Harrison" = "Harrison River (River-Type)",
           "Late Shuswap" = "Shuswap Complex_Late", "Late Stuart" = "Takla/Trembleur/Stuart_Summer",
           "Nadina" = "Nadina-Francois-Early Summer", "Pitt" = "Pitt_Early Summer",
           "Portage" = "Seton-Late", "Quesnel" = "Quesnel_Summer", "Raft" = "Kamloops_Early Summer",
           "Stellako" = "Francois/Fraser_Summer", "Weaver" = "Harrison-upstream migrating_Late")
ages <- c("0.1", "0.2", "0.3", "0.4", "0.5", "1.1", "1.2", "1.3", "1.4", "2.1", "2.2", "2.3", "2.4")
fraser <- knb[knb$Stock %in% names(pairs), ]
# Gates has a second row for some brood years, with UseFlag 0 and no recruits; keep the other one.
fraser <- fraser[order(fraser$Stock, fraser$BroodYear, -number(fraser$UseFlag)), ]
fraser <- fraser[!duplicated(fraser[, c("Stock", "BroodYear")]), ]
fraser$unit <- pairs[fraser$Stock]
m <- merge(fraser, dfo, by.x = c("unit", "BroodYear"), by.y = c("unit", "Year"))
age_matrix <- function(prefix) {
  x <- sapply(ages, function(a) number(m[[paste0(prefix, a)]]))
  x[is.na(x)] <- 0
  x
}
k_age <- age_matrix("R")
d_age <- age_matrix("NRec")
knb_total <- number(m$TotalRecruits)
dfo_total <- number(m$NTotRec)
both_recruits <- !is.na(knb_total) & !is.na(dfo_total)
totals_agree <- within_one(knb_total, dfo_total)
ages_agree <- rowSums(k_age > 0 & d_age > 0 & abs(k_age - d_age) > 1) == 0
show("Stock-years with a recruit total in both", sum(both_recruits))
show("... where every age class that both report agrees", sum(both_recruits & ages_agree))
show("... where recruit totals agree within one fish", sum(totals_agree))

# Give each stock-year outside the one-fish tolerance equal weight.
different <- both_recruits & !totals_agree
show("... where recruit totals differ by more than one fish", sum(different))
if (!any(different)) stop("No recruit totals differ by more than one fish.")
if (any(dfo_total[different] <= 0)) stop("A percentage difference requires a positive DFO total.")
pct_diff <- 100 * abs(knb_total[different] - dfo_total[different]) / dfo_total[different]
quartiles <- quantile(pct_diff, c(0.25, 0.5, 0.75), names = FALSE)
show("Median absolute difference for those stock-years (% of DFO total)", round(quartiles[2], 1))
show("25th to 75th percentile (% of DFO total)", sprintf("%.1f to %.1f", quartiles[1], quartiles[3]))
show("Interquartile range (percentage points)", round(quartiles[3] - quartiles[1], 1))

both_spawners <- !is.na(number(m$TotalEscapement)) & !is.na(number(m$EFS))
show("Stock-years with KNB escapement and DFO effective female spawners", sum(both_spawners))
show("... where the two are equal", sum(within_one(number(m$TotalEscapement), number(m$EFS))))

# 5. Harrison River in DFO's 2015 database ----------------------------------------

heading("5. Harrison River Sockeye Salmon in DFO's 2015 database")
h <- dfo[dfo$unit == "Harrison River (River-Type)" & !is.na(number(dfo$NTotRec)), ]
r01 <- number(h$NRec0.1); r02 <- number(h$NRec0.2); r03 <- number(h$NRec0.3)
share <- r03 / (r01 + r02 + r03)
show("Brood years with a recruit total", nrow(h))
show("... where the total equals ages 0.1 + 0.2 only", sum(within_one(number(h$NTotRec), r01 + r02)))
show("Median share of age 0.3 (four-year-old) recruits, percent", round(100 * median(share)))
show("Years where age 0.3 is more than half of the recruits", sum(share > 0.5))

# 6. Other British Columbia stocks in the KNB stock list --------------------------

heading("6. British Columbia stocks outside the Fraser River in the KNB stock list")
stocks <- read_csv_file(files[["knb_stocks"]])
received <- stocks[stocks$Date.data.obtained %in% "9/1/17" & stocks$Source.ID %in% 8:10, ]
set_aside <- grepl("assumed fixed age", received[[ncol(received)]])
in_data <- received$Stock.ID %in% knb$Stock.ID
show("Stocks received on 2017-09-01 from sources 8 to 10", nrow(received))
show("... marked 'assumed fixed age'", sum(set_aside))
show("... with rows in the KNB data file", paste(received$Stock[in_data], collapse = ", "))
o <- merge(knb[knb$Stock == "Owikeno", ], dfo[dfo$unit == "Owikeno", ], by.x = "BroodYear", by.y = "Year")
show("Owikeno brood years in both KNB and DFO's database", nrow(o))
show("... with equal spawners", sum(within_one(number(o$TotalEscapement), number(o$Spawner))))
show("... with equal recruit totals", sum(within_one(number(o$TotalRecruits), number(o$NTotRec))))
