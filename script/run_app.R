args <- commandArgs(trailingOnly = FALSE)
file_arg <- args[grepl("^--file=", args)]

if (length(file_arg) > 0) {
  script_path <- normalizePath(sub("^--file=", "", file_arg[1]), winslash = "/", mustWork = TRUE)
  project_dir <- dirname(dirname(script_path))
} else {
  project_dir <- normalizePath("C:/Users/LENOVO/Downloads/probstat_J0403251052", winslash = "/", mustWork = TRUE)
}

shiny::runApp(
  appDir = file.path(project_dir, "app"),
  host = "127.0.0.1",
  port = 3838,
  launch.browser = !identical(tolower(Sys.getenv("SHINY_LAUNCH_BROWSER", "true")), "false")
)
