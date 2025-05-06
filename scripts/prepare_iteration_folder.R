#' Prepare GGIR Output Folder for a New Iteration
#'
#' Sets up and cleans the GGIR directory structure for a new evaluation iteration.
#' Copies the required meta and milestone files for GGIR parts 1 and 2 processing.
#'
#' @param paths Character vector of file paths (part 1) to copy into iteration folder.
#'              Assumes filenames begin with 'meta_' and follow GGIR naming conventions.
#' @note The folder to be used in the iteration is created in "data/processed/" directory
#' and is named "output_optimization". CAUTION: In the case this folder already exists, 
#' the function will remove all the data in the folder and copy only the files provided
#' in \code{paths}.

prepare_iteration_folder = function(paths) {
  suppressWarnings({
    dir.create("data/processed/output_optimization/meta/basic", recursive = TRUE)
    dir.create("data/processed/output_optimization/meta/ms2.out", recursive = TRUE)
    dir.create("data/processed/output_optimization/results/QC", recursive = TRUE)
  })
  folders = c("basic", "ms2.out", "ms3.out", "ms4.out")
  for (folder in folders) {
    files = dir(file.path("data/processed/output_optimization/meta", folder), full.names = TRUE)
    if (length(files) > 0) file.remove(files)
  }
  p1 = file.path("data", "processed", "output_optimization", "meta", "basic", basename(paths))
  pathsp2 = gsub("basic/meta_", "ms2.out/", paths)
  p2 = gsub("basic/meta_", "ms2.out/", p1)
  file.copy(paths, p1)
  file.copy(pathsp2, p2)
}
