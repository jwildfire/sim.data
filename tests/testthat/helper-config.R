# The study files of the tests, what each is read into, and the list of its
# settings from ds_settings() (study_files.json).
# The same file holds the JavaScript reader (tools/check-config.mjs).
study_fixtures <- function(dir) list.files(dir, "^study_[a-z0-9-]+\\.yaml$", full.names = TRUE)

study_files_json <- function(files, pretty = FALSE) {
  workflows <- ds_workflows()
  or_error <- function(expr) tryCatch(expr, error = function(e) list(error = conditionMessage(e)))
  one <- function(f) {
    document <- or_error(sim.data:::read_document(f, "study"))
    settings <- or_error({
      config <- ds_config(f, workflows)
      x <- unclass(config)
      if (!is.null(x$protocol)) x$protocol <- unclass(x$protocol)[c("params", "reference", "notes")]
      if (!is.null(x$protocol)) x$protocol$notes <- I(as.character(x$protocol$notes))
      # A list without names would be [], not {}.
      if (!length(x$reference)) x$reference <- structure(list(), names = character())
      list(settings = x[c("id", "seed", "params", "reference", "protocol")], list = or_error(ds_settings(config, workflows)))
    })
    c(list(file = basename(f), document = document), settings)
  }
  jsonlite::toJSON(lapply(files, one),
    auto_unbox = TRUE, dataframe = "rows", na = "null", null = "null", digits = I(17), pretty = pretty
  )
}
