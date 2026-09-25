# Real Lombardy profession mobility fixture, read from the data lake.
#
# Until 2026-09 this 130x130 matrix was read from
# data_pipeline/output/dashboard/profession_matrix_8day.rds. That directory is
# no longer rewritten by the pipelines in service and is being retired: the
# current source is out_residence.profession_matrix_8day in the data lake
# (dismissioni_data_pipeline.md, entries L2 and L3).
#
# The fixture is aggregate (profession-by-profession transition counts), so it
# is read without dati_personali.

LAKE_FIXTURE_ID <- "out_residence.profession_matrix_8day"

# TRUE when the data lake can be reached: dlake installed, DATALAKE_DIR set
# and pointing at an existing directory.
lake_fixture_available <- function() {
  requireNamespace("dlake", quietly = TRUE) &&
    nzchar(Sys.getenv("DATALAKE_DIR")) &&
    dir.exists(Sys.getenv("DATALAKE_DIR"))
}

# Why the lake cannot be reached. Used as the skip message, so that a skipped
# run says which precondition is missing instead of naming an absent file.
lake_fixture_reason <- function() {
  if (!requireNamespace("dlake", quietly = TRUE)) {
    return("data lake unreachable: package 'dlake' is not installed")
  }
  dir <- Sys.getenv("DATALAKE_DIR")
  if (!nzchar(dir)) {
    return("data lake unreachable: DATALAKE_DIR is not set")
  }
  sprintf(
    "data lake unreachable: DATALAKE_DIR points to '%s', which does not exist",
    dir
  )
}

# The fixture itself, with the row/column totals as the pipeline produces it.
# No file fallback on purpose: if the lake is reachable but the dataset is
# missing, the error must surface instead of silently skipping the test.
load_lake_profession_matrix <- function() {
  dlake::lake_get(LAKE_FIXTURE_ID)
}
