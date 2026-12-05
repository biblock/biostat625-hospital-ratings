# Helpers for reading the yearly SPARCS CSVs into one consistent schema.

# Column names change slightly across years (e.g. "Facility ID" vs
# "Permanent Facility Id", "Source of Payment 1" vs "Payment Typology 1").
# Each target column lists the snake_case source names it may appear under.
sparcs_aliases <- list(
  facility_id                  = c("facility_id", "permanent_facility_id"),
  discharge_year               = "discharge_year",
  age_group                    = "age_group",
  gender                       = "gender",
  race                         = "race",
  ethnicity                    = "ethnicity",
  type_of_admission            = "type_of_admission",
  patient_disposition          = "patient_disposition",
  length_of_stay               = "length_of_stay",
  apr_drg_code                 = "apr_drg_code",
  apr_mdc_code                 = "apr_mdc_code",
  apr_severity_of_illness_code = "apr_severity_of_illness_code",
  apr_risk_of_mortality        = "apr_risk_of_mortality",
  payment_1                    = c("source_of_payment_1", "payment_typology_1"),
  emergency_department_ind     = "emergency_department_indicator",
  abortion_edit_ind            = "abortion_edit_indicator"
)

to_snake <- function(x) {
  x <- gsub("[^a-z0-9]+", "_", tolower(x))
  gsub("^_+|_+$", "", x)
}

# Build the SELECT list that maps one file's header onto the target schema.
# Columns a year doesn't have come through as NULL, and are reported.
build_select <- function(header, aliases = sparcs_aliases) {
  snake <- to_snake(header)
  exprs <- vapply(names(aliases), function(target) {
    src <- intersect(aliases[[target]], snake)
    if (length(src) == 0) return(sprintf("NULL::VARCHAR AS %s", target))
    sprintf('trim("%s") AS %s', header[match(src[1], snake)], target)
  }, character(1))
  missing <- names(aliases)[grepl("^NULL", exprs)]
  if (length(missing)) message("  missing columns: ", paste(missing, collapse = ", "))
  paste(exprs, collapse = ",\n  ")
}

# Convert one yearly CSV to Parquet with the common schema (all text; types
# are set when the analysis cohort is built). DuckDB streams the file, so
# memory use stays well below the file size.
ingest_sql <- function(csv_path, out_path,
                       header = names(utils::read.csv(csv_path, nrows = 1, check.names = FALSE))) {
  sprintf(
    "COPY (SELECT\n  %s\nFROM read_csv('%s', header = true, all_varchar = true))\n  TO '%s' (FORMAT parquet, COMPRESSION zstd);",
    build_select(header), csv_path, out_path)
}

ingest_year <- function(con, csv_path, out_path) {
  DBI::dbExecute(con, ingest_sql(csv_path, out_path))
}
