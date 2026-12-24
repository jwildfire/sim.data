# The made-up protocols of the tests, and the settings kept beside each. The
# same files hold the JavaScript reader (tools/check-protocol.mjs).
protocol_fixtures <- function(dir) list.files(dir, "^protocol_[a-z]+\\.json$", full.names = TRUE)
protocol_settings_file <- function(file) sub("\\.json$", ".settings.json", file)

# The settings as JSON: rows as objects, a missing value as null.
protocol_json <- function(p, pretty = FALSE) {
  jsonlite::toJSON(
    list(params = p$params, reference = p$reference, notes = I(as.character(p$notes))),
    auto_unbox = TRUE, dataframe = "rows", na = "null", null = "null", digits = NA, pretty = pretty
  )
}
