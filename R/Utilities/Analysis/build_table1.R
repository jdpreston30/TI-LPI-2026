#* Analysis Utility: Table 1 Builder
# Builds manuscript Table 1 from the deduplicated cohort using TernTables::ternD().
# Auto-loaded by 00b_setup.R.

#' Section headers for Table 1, in display order
table1_sections <- c(
  "Demographics and Injury Details",
  "Thoracic Irrigation Details"
)

#' Build manuscript Table 1
#'
#' Renames variables to their display labels, recodes sex and mechanism to
#' single Y/N rows, summarizes with ternD() (all continuous variables as
#' median [IQR]), and inserts the two section-header rows.
#'
#' Patient-level variables (age, sex, ISS, mechanism, injury-to-irrigation time)
#' are blanked on the second record of each bilateral patient upstream
#' (01_analysis.R section 2.2), so ternD() summarizes them over 92 patients;
#' hemothorax and irrigation volumes are summarized over all 94 LPIs.
#'
#' @param cohort Data frame. test_dedup from 01_analysis.R.
#' @param value_header Character. Header for the values column.
#' @param ... Passed to ternD() (e.g. methods_doc, methods_filename).
#'
#' @return A tibble with columns Variable and value_header, section rows included.
build_table1 <- function(cohort,
                         value_header = "n (%) or Median [IQR]",
                         ...) {
  tbl_data <- cohort %>%
    transmute(
      `Age (years)`                     = age,
      `Sex (Male)`                      = factor(if_else(sex == "M", "Y", "N"), levels = c("N", "Y")),
      `Injury Severity Score`           = iss,
      `Penetrating Mechanism`           = factor(if_else(mechanism == "Penetrating", "Y", "N"), levels = c("N", "Y")),
      `Injury to Irrigation Time (min)` = as.numeric(ems_to_ti_calc),
      `Total Hemothorax Volume (mL)`    = total_htx_volume,
      `Irrigation Volume (mL)`          = irrigation_volume
    )
  continuous <- c("Age (years)", "Injury Severity Score", "Injury to Irrigation Time (min)",
                  "Total Hemothorax Volume (mL)", "Irrigation Volume (mL)")
  desc <- ternD(
    data          = tbl_data,
    force_ordinal = continuous, # report every continuous variable as median [IQR]
    smart_rename  = FALSE,
    open_doc      = FALSE,
    ...
  )
  # ternD names its value column "Total\n(N = ...)"; standardize it
  names(desc) <- c("Variable", value_header)
  # ternD title-cases labels even with smart_rename = FALSE ("Age (Years)");
  # restore the exact display labels by case-insensitive match
  labels <- names(tbl_data)
  hit <- match(tolower(desc$Variable), tolower(labels))
  desc$Variable <- ifelse(is.na(hit), desc$Variable, labels[hit])
  section_row <- function(title) {
    tibble(Variable = title, !!value_header := "")
  }
  demo_vars <- c("Age (years)", "Sex (Male)", "Injury Severity Score", "Penetrating Mechanism")
  irr_vars  <- c("Injury to Irrigation Time (min)", "Total Hemothorax Volume (mL)", "Irrigation Volume (mL)")
  pick <- function(vars) {
    desc %>%
      filter(Variable %in% vars) %>%
      arrange(match(Variable, vars))
  }
  out <- bind_rows(
    section_row(table1_sections[1]), pick(demo_vars),
    section_row(table1_sections[2]), pick(irr_vars)
  )
  # Fail loudly if TernTables changes its labels and rows go missing
  missing_rows <- setdiff(c(demo_vars, irr_vars), out$Variable)
  if (length(missing_rows) > 0) {
    stop("Table 1 rows missing from ternD() output: ", paste(missing_rows, collapse = ", "))
  }
  out
}
