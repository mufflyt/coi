# Invented files, made once for each study and shared by the tests of the rerun.
made_once <- new.env()
practice_for <- function(study) {
  if (is.null(made_once[[study]])) made_once[[study]] <- create_practice_files(
    study, tempfile("practice"), n_doctors = if (study == "imvexxy") 1500 else 1200,
    random_seed = 9, verbose = FALSE)
  made_once[[study]]
}
quick_rerun <- function(study, ..., practice = practice_for(study),
                        output_folder = tempfile("rerun"), samples = 6) {
  rerun_study(study, practice$reference_path, practice$link_paths,
              practice$database_paths, output_folder, samples = samples,
              smallest_database_bytes = 1000, verbose = FALSE, ...)
}
read_tables <- function(rerun) {
  table_paths <- list.files(file.path(rerun$output_folder, "tables"), "[.]csv$",
                            recursive = TRUE)
  table_paths <- table_paths[basename(table_paths) != "run_record.csv"]
  lapply(stats::setNames(table_paths, table_paths), \(table_path) readLines(
    file.path(rerun$output_folder, "tables", table_path)))
}
needs_duckdb <- function() testthat::skip_if_not_installed("duckdb")
