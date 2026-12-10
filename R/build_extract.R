# Build the householder extract from the raw 2024 ACS 1-year PUMS.
# Run once: Rscript R/build_extract.R
suppressPackageStartupMessages(library(data.table))
data_dir <- "data"

# ---- Run once: build the householder extract from the raw 2024 ACS 1-year PUMS ----
# Inputs: csv_hus.zip and csv_pus.zip downloaded from
# https://www2.census.gov/programs-surveys/acs/data/pums/2024/1-Year/
# Output: data/acs2024_householders.csv.gz (one row per occupied housing unit)
hcols <- c("SERIALNO", "REGION", "STATE", "TYPEHUGQ", "NP", "HINCP", "ADJINC",
           "FHINCP", "WGTP", paste0("WGTP", 1:80))
pcols <- c("SERIALNO", "RELSHIPP", "SCHL", "AGEP", "RAC1P", "HISP", "SEX",
           "OCCP", "FSCHLP")
read_zip <- function(zipfile, member, cols)
  fread(cmd = sprintf("unzip -p '%s' %s", zipfile, member), select = cols,
        colClasses = list(character = "SERIALNO"))
hus <- rbindlist(lapply(c("psam_husa.csv", "psam_husb.csv"), function(m)
  read_zip(file.path(data_dir, "csv_hus.zip"), m, hcols)))
pus <- rbindlist(lapply(c("psam_pusa.csv", "psam_pusb.csv"), function(m)
  read_zip(file.path(data_dir, "csv_pus.zip"), m, pcols)))[RELSHIPP == 20]
counts <- data.table(hus_records = nrow(hus), gq = sum(hus$TYPEHUGQ != 1),
                     housing_units = sum(hus$TYPEHUGQ == 1))
hh <- merge(hus[TYPEHUGQ == 1 & NP >= 1], pus, by = "SERIALNO")   # occupied units
hh[, income := as.numeric(HINCP) * ADJINC / 1e6]                  # 2024 dollars
fwrite(hh, file.path(data_dir, "acs2024_householders.csv.gz"))
fwrite(counts, file.path(data_dir, "record_counts.csv"))
rm(hus, pus, hh); invisible(gc())
