# Small SQL text helpers. They work on text only and never run SQL.

`%||%` <- function(a, b) if (is.null(a)) b else a

# Replace the contents of string literals, quoted identifiers and comments
# with spaces, keeping the length of the text, so pattern matching sees only
# SQL code. The quote characters themselves are kept. String literals are
# '...' (with '' inside), E'...' (with backslash escapes as well) and
# dollar-quoted $$...$$ or $tag$...$tag$. With `keep_idents = TRUE` the
# contents of "quoted identifiers" are kept.
sql_strip <- function(sql, keep_idents = FALSE) {
  chars <- strsplit(sql, "", fixed = TRUE)[[1]]
  n <- length(chars)
  out <- chars
  i <- 1L
  state <- "code"
  dollar <- ""
  word_char <- function(ch) grepl("^[A-Za-z0-9_]$", ch)
  while (i <= n) {
    ch <- chars[[i]]
    nxt <- if (i < n) chars[[i + 1L]] else ""
    prev <- if (i > 1L) chars[[i - 1L]] else ""
    if (state == "code") {
      if (ch == "'") {
        before <- if (i > 2L) chars[[i - 2L]] else ""
        escaped <- prev %in% c("e", "E") && !word_char(before)
        state <- if (escaped) "estring" else "string"
      } else if (ch == "\"") {
        state <- "ident"
      } else if (ch == "-" && nxt == "-") {
        state <- "line"
        out[[i]] <- " "
      } else if (ch == "/" && nxt == "*") {
        state <- "block"
        out[[i]] <- " "
      } else if (ch == "$" && !word_char(prev)) {
        rest <- paste(chars[i:min(n, i + 64L)], collapse = "")
        m <- regmatches(rest, regexpr("^\\$([A-Za-z_][A-Za-z0-9_]*)?\\$", rest))
        if (length(m)) {
          dollar <- m
          state <- "dollar"
          i <- i + nchar(m)
          next
        }
      }
    } else if (state == "string" || state == "ident") {
      q <- if (state == "string") "'" else "\""
      keep <- state == "ident" && keep_idents
      if (ch == q && nxt == q) {
        if (!keep) {
          out[[i]] <- " "
          out[[i + 1L]] <- " "
        }
        i <- i + 1L
      } else if (ch == q) {
        state <- "code"
      } else if (!keep) {
        out[[i]] <- " "
      }
    } else if (state == "estring") {
      if (ch == "\\" && i < n) {
        out[[i]] <- " "
        out[[i + 1L]] <- " "
        i <- i + 1L
      } else if (ch == "'" && nxt == "'") {
        out[[i]] <- " "
        out[[i + 1L]] <- " "
        i <- i + 1L
      } else if (ch == "'") {
        state <- "code"
      } else {
        out[[i]] <- " "
      }
    } else if (state == "dollar") {
      k <- nchar(dollar)
      if (ch == "$" && i + k - 1L <= n && paste(chars[i:(i + k - 1L)], collapse = "") == dollar) {
        state <- "code"
        i <- i + k
        next
      }
      out[[i]] <- " "
    } else if (state == "line") {
      if (ch == "\n") state <- "code" else out[[i]] <- " "
    } else if (state == "block") {
      out[[i]] <- " "
      if (ch == "*" && nxt == "/") {
        out[[i + 1L]] <- " "
        i <- i + 1L
        state <- "code"
      }
    }
    i <- i + 1L
  }
  paste(out, collapse = "")
}

# Split SQL text into statements on semicolons outside literals and
# comments. Empty statements (and statements that are only comments) are
# dropped.
sql_split <- function(sql) {
  stripped <- sql_strip(sql)
  pos <- gregexpr(";", stripped, fixed = TRUE)[[1]]
  if (pos[[1]] == -1L) {
    parts <- sql
  } else {
    starts <- c(1L, pos + 1L)
    ends <- c(pos - 1L, nchar(sql))
    parts <- substring(sql, starts, ends)
  }
  parts <- trimws(parts)
  keep <- nzchar(trimws(vapply(parts, sql_strip, character(1), USE.NAMES = FALSE)))
  parts[keep]
}

# Whether SQL text can stand as one column of a SELECT: one expression, with one
# value for a row. Not so a list of columns, a star, a name after AS, a function
# that gives rows, such as unnest(), one that runs SQL held in a text, such as
# query(), or a quote or comment that would take in what follows.
sql_one_expression <- function(sql) {
  s <- tolower(sql_strip(paste(sql, "AS x")))
  if (!endsWith(s, " as x")) return(FALSE)
  s <- substring(s, 1L, nchar(s) - 5L)
  if (!nzchar(trimws(s))) return(FALSE)
  s <- gsub("\\bcount\\s*\\(\\s*\\*\\s*\\)", "", s, perl = TRUE)
  if (grepl("(^|[(,.])\\s*\\*", s, perl = TRUE)) return(FALSE)
  if (grepl(paste0(
    "\\b(unnest|unlist|generate_subscripts|regexp_split_to_table|columns|",
    "query|query_table|json_execute_serialized_sql)\\s*\\("
  ), s, perl = TRUE)) return(FALSE)
  # What is in brackets may have commas and AS.
  while (!identical(s, inner <- gsub("\\([^()]*\\)|\\[[^][]*\\]|\\{[^{}]*\\}", " ", s))) s <- inner
  !grepl("[],;(){}[]|\\bas\\b", s, perl = TRUE)
}

# Quote a value as an SQL string literal.
sql_quote <- function(x) {
  paste0("'", gsub("'", "''", as.character(x), fixed = TRUE), "'")
}

# Text of a scalar step parameter (YAML may give a number or a boolean).
sql_text <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  if (is.logical(x)) {
    return(if (isTRUE(x)) "TRUE" else "FALSE")
  }
  if (is.numeric(x)) {
    return(format(x, scientific = FALSE, digits = 15))
  }
  as.character(x)
}

# The identifier rule for workflow ids, event types, column and table names.
is_ident <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) &&
    grepl("^[a-z][a-z0-9_]*$", x)
}

# Functions and clauses that would make a run depend on something other than
# the seed, the event ids and the draw names: random numbers, the clock,
# sequences, unordered picks, samples, files and session state. The check is
# on the text, after literals and comments are blanked out; it catches the
# common cases, not every possible one.
forbidden_patterns <- c(
  "random()" = "\\b(random|rand)\\s*\\(",
  "setseed()" = "\\bsetseed\\s*\\(",
  "uuid()" = "\\b(gen_random_uuid|uuid|uuidv4|uuidv7)\\s*\\(",
  "now()" = "\\bnow\\s*\\(",
  "current_date" = "\\bcurrent_date\\b",
  "current_time" = paste0(
    "\\b(current_time|current_timestamp|current_localtime|current_localtimestamp|",
    "localtime|localtimestamp|transaction_timestamp|statement_timestamp|clock_timestamp)\\b"
  ),
  "today()" = "\\btoday\\s*\\(",
  "get_current_time()" = "\\bget_current_[a-z_]+\\s*\\(",
  "nextval()" = "\\b(nextval|currval)\\s*\\(",
  "hash()" = "\\bhash\\s*\\(",
  "txid_current()" = "\\btxid_current\\s*\\(",
  "any_value()" = "\\b(any_value|arbitrary|first|last)\\s*\\(",
  "arg_max()" = "\\b(arg_max|arg_min|argmax|argmin|max_by|min_by|mode)\\s*\\(",
  "sample" = "\\b(tablesample|using\\s+sample)\\b",
  "approximate aggregate" = "\\b(approx_[a-z_]+|reservoir_quantile)\\s*\\(",
  "named window" = "\\bover\\s+[a-z_]",
  "file read" = paste0(
    "\\b(read_[a-z_]+|glob|parquet_scan|parquet_metadata|parquet_schema|sniff_csv|",
    "getenv|current_setting|duckdb_[a-z_]+|pragma_[a-z_]+)\\s*\\(|\\b(from|join)\\s+'"
  ),
  "session statement" = paste0(
    "^\\s*(copy|attach|detach|install|load|pragma|set|reset|export|import|use|call|",
    "checkpoint|vacuum|begin|commit|rollback)\\b"
  )
)

# Window functions whose result depends on row order, and aggregates whose
# result depends on input order. Both need ORDER BY.
ordered_windows <- c(
  "row_number", "rank", "dense_rank", "ntile", "lag", "lead", "first_value",
  "last_value", "nth_value", "percent_rank", "cume_dist"
)
ordered_aggregates <- c("string_agg", "group_concat", "listagg", "array_agg", "list")

# Position of the parenthesis that closes the one at `open` (positions are
# character indexes into the character vector `ch`); NA when unbalanced.
paren_close <- function(ch, open) {
  depth <- 0L
  for (j in open:length(ch)) {
    if (ch[[j]] == "(") depth <- depth + 1L
    if (ch[[j]] == ")") {
      depth <- depth - 1L
      if (depth == 0L) return(j)
    }
  }
  NA_integer_
}

# For each call of a function in `fns`: its argument text and the window
# text after OVER ("" when there is none). `s` is stripped lower case text.
sql_calls <- function(s, fns) {
  ch <- strsplit(s, "", fixed = TRUE)[[1]]
  pat <- paste0("\\b(", paste(fns, collapse = "|"), ")\\s*\\(")
  m <- gregexpr(pat, s, perl = TRUE)[[1]]
  if (m[[1]] == -1L) return(list())
  lapply(seq_along(m), function(k) {
    open <- m[[k]] + attr(m, "match.length")[[k]] - 1L
    close <- paren_close(ch, open)
    if (is.na(close)) return(list(args = substring(s, open + 1L), over = ""))
    args <- substring(s, open + 1L, close - 1L)
    rest <- substring(s, close + 1L)
    over <- ""
    o <- regexpr("^\\s*(filter\\s*\\([^()]*\\)\\s*)?over\\s*\\(", rest, perl = TRUE)
    if (o > 0L) {
      rch <- strsplit(rest, "", fixed = TRUE)[[1]]
      wopen <- attr(o, "match.length")
      wclose <- paren_close(rch, wopen)
      over <- if (is.na(wclose)) substring(rest, wopen) else substring(rest, wopen, wclose)
    }
    list(args = args, over = over)
  })
}

has_order_by <- function(x) grepl("\\border\\s+by\\b", x, perl = TRUE)

sql_forbidden <- function(sql) {
  s <- tolower(sql_strip(sql))
  hits <- names(forbidden_patterns)[
    vapply(forbidden_patterns, function(p) grepl(p, s, perl = TRUE), logical(1))
  ]
  # Session statements are checked at the start of every statement.
  stmts <- vapply(sql_split(sql), function(x) tolower(sql_strip(x)), character(1))
  if (any(grepl(forbidden_patterns[["session statement"]], stmts, perl = TRUE))) {
    hits <- union(hits, "session statement")
  }
  for (w in sql_calls(s, ordered_windows)) {
    if (nzchar(w$over) && !has_order_by(w$over)) hits <- c(hits, "window without ORDER BY")
  }
  for (a in sql_calls(s, ordered_aggregates)) {
    if (!has_order_by(a$args) && !(nzchar(a$over) && has_order_by(a$over))) {
      hits <- c(hits, "aggregate without ORDER BY")
    }
  }
  for (st in stmts) {
    if (grepl("\\blimit\\b", st, perl = TRUE) && !has_order_by(st)) hits <- c(hits, "LIMIT without ORDER BY")
    if (grepl("\\bdistinct\\s+on\\b", st, perl = TRUE) && !has_order_by(st)) {
      hits <- c(hits, "DISTINCT ON without ORDER BY")
    }
  }
  # A quoted name followed by ( is a function call that the patterns above
  # cannot see, except after INTO, TABLE or VIEW where it is a column list.
  k <- tolower(sql_strip(sql, keep_idents = TRUE))
  q <- gregexpr("\"[^\"]*\"\\s*\\(", k, perl = TRUE)[[1]]
  if (q[[1]] != -1L) {
    for (p in q) {
      before <- substring(k, 1L, p - 1L)
      if (!grepl("\\b(into|table|view|exists)\\s*$", before, perl = TRUE)) {
        hits <- c(hits, "quoted function name")
      }
    }
  }
  unique(hits)
}

# A table name in SQL: an optional schema (and catalog), then the name, each
# plain or "quoted". Returns the bare lower case names.
table_name_pat <- "((?:(?:\"[^\"]*\"|[a-z_][a-z0-9_]*)\\s*\\.\\s*){0,2})(\"[^\"]*\"|[a-z_][a-z0-9_]*)"

bare_name <- function(x) {
  x <- sub(paste0("^", table_name_pat, "$"), "\\2", trimws(x), perl = TRUE)
  gsub("\"", "", x, fixed = TRUE)
}

# Names after a keyword pattern `kw` (a regex ending in \\s+). With
# `tables_only`, table functions (a name followed by "(") are skipped, and
# so is FROM inside extract(), substring(), trim(), overlay() and
# position(), where it does not name a table.
names_after <- function(sql, kw, tables_only = FALSE) {
  s <- tolower(sql_strip(sql, keep_idents = TRUE))
  pat <- paste0(kw, table_name_pat, if (tables_only) "(\\s*\\()?" else "")
  g <- gregexpr(pat, s, perl = TRUE)[[1]]
  m <- regmatches(s, list(g))[[1]]
  if (!length(m)) return(character())
  keep <- rep(TRUE, length(m))
  if (tables_only) {
    ch <- strsplit(s, "", fixed = TRUE)[[1]]
    for (k in seq_along(m)) {
      if (grepl("\\($", m[[k]])) {
        keep[[k]] <- FALSE
        next
      }
      depth <- 0L
      j <- g[[k]] - 1L
      while (j >= 1L) {
        if (ch[[j]] == ")") depth <- depth + 1L
        if (ch[[j]] == "(") {
          if (depth == 0L) break
          depth <- depth - 1L
        }
        j <- j - 1L
      }
      if (j >= 1L && grepl("\\b(extract|substring|trim|overlay|position)\\s*$", substring(s, 1L, j - 1L), perl = TRUE)) {
        keep[[k]] <- FALSE
      }
    }
  }
  nm <- sub(paste0("^", kw), "", m[keep], perl = TRUE)
  unique(bare_name(nm))
}

# Every table name after FROM or JOIN, apart from table functions and the
# names of common table expressions.
sql_tables <- function(sql) {
  nm <- names_after(sql, "\\b(?:from|join)\\s+", tables_only = TRUE)
  s <- tolower(sql_strip(sql, keep_idents = TRUE))
  cte <- regmatches(s, gregexpr("(\"[^\"]*\"|[a-z_][a-z0-9_]*)\\s+as\\s*(not\\s+)?(materialized\\s+)?\\(", s, perl = TRUE))[[1]]
  cte <- gsub("\"", "", sub("\\s.*$", "", cte), fixed = TRUE)
  setdiff(nm, c(cte, "lateral"))
}

# Table names after FROM or JOIN that are in `known`.
sql_reads <- function(sql, known) {
  nm <- sql_tables(sql)
  unique(nm[nm %in% known])
}

# Table names after INSERT INTO.
sql_appends <- function(sql) {
  names_after(sql, "\\binsert\\s+(?:or\\s+(?:replace|ignore)\\s+)?into\\s+")
}

# Table names after INSERT INTO that are not followed by BY NAME.
sql_appends_by_position <- function(sql) {
  s <- tolower(sql_strip(sql, keep_idents = TRUE))
  pat <- paste0("\\binsert\\s+(?:or\\s+(?:replace|ignore)\\s+)?into\\s+", table_name_pat, "(\\s+by\\s+name\\b)?")
  m <- regmatches(s, gregexpr(pat, s, perl = TRUE))[[1]]
  m <- m[!grepl("\\s+by\\s+name$", m, perl = TRUE)]
  unique(bare_name(sub("^\\binsert\\s+(or\\s+(replace|ignore)\\s+)?into\\s+", "", m, perl = TRUE)))
}

# Table or view names after CREATE [OR REPLACE] [TEMP] TABLE|VIEW.
sql_creates <- function(sql) {
  names_after(sql, paste0(
    "\\bcreate\\s+(?:or\\s+replace\\s+)?(?:(?:temp|temporary)\\s+)?(?:table|view)\\s+",
    "(?:if\\s+not\\s+exists\\s+)?"
  ))
}
