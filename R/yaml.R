# A study file or protocol file in YAML is plain YAML: names, lists, texts,
# numbers, true, false, null and comments, in one document. What else YAML has
# is refused here, before the yaml package sees the file: with it a few lines
# can stand for more than memory holds, and readers do not read it alike.
#
# The file may be anyone's. scan_yaml() goes over the bytes once, from left to
# right, and every turn of its loop moves on. Where the next line break, quote
# or end of a word is, it looks up in tables that ahead() makes in one go: it
# never searches from where it stands. The only patterns run over the text are
# the word null, odd_number and zero_number, which can start only where a number
# starts.

most_yaml <- 1e6
# Every name, value of a list and level takes one of the marks, and the time
# the yaml package needs grows with the square of the names in one mapping and
# of the lists side by side.
most_yaml_marks <- 40000L
yaml_marks <- function(b) sum(b %in% utf8ToInt(":,[{") | (b == 45L & c(b[-1L], 10L) %in% c(9L, 10L, 13L, 32L)))

# What is refused, and what to write instead.
yaml_refused <- c(
  anchor = "an anchor (&); write the value out at each place, or put a text that starts with & in quotes.",
  alias = "an alias (*); write the value out, or put a text that starts with * in quotes.",
  tag = "a tag (!); write the value without it, or put a text that starts with ! in quotes.",
  merge = "a merge key (<<); write the names and values out.",
  name = "a name that is a list or a mapping; write a name as one text.",
  null = "a name that is null or ~; write another name, or put it in quotes.",
  zero = "a whole number that starts with a zero, such as 012; put it in quotes, or write it without the zero.",
  after = "a text or a list right after a closing ] or }; put a comma between the two.",
  question = "a ? in front of a name or a text; write it as name: value, or put the text in quotes.",
  percent = "a % at its start; take the line out.",
  document = "the start of a second document; keep one document in a file."
)

# The text of a YAML file, from its bytes, ready for the yaml package; or a
# stop with one sentence. `unread` is how that sentence starts.
checked_yaml <- function(bytes, what, unread) {
  # Without a line break at its end the yaml package would cut one off a block text.
  if (!any(utils::tail(bytes, 1L) == as.raw(c(10L, 13L)))) bytes <- c(bytes, as.raw(10L))
  b <- as.integer(bytes)
  # Line breaks in YAML 1.1 and not in 1.2, so readers disagree on where a text
  # or a comment ends: U+0085, U+2028 and U+2029 as bytes.
  next_b <- c(b[-1L], 0L)
  if (any((b == 0xC2L & next_b == 0x85L) | (b == 0xE2L & next_b == 0x80L & c(next_b[-1L], 0L) %in% c(0xA8L, 0xA9L)))) {
    stop(unread, "it holds a rare line break (U+0085, U+2028 or U+2029). Write it as an escape in a quoted text, such as \"\\u2028\".",
      call. = FALSE
    )
  }
  # A byte order mark, U+FEFF. The caller took off the one that may start a file.
  # The yaml package skips one more there and at the start of any line, so what
  # follows it is YAML and not the text it would be here.
  if (any(b == 0xEFL & next_b == 0xBBL & c(next_b[-1L], 0L) == 0xBFL)) {
    stop(unread, "it holds a byte order mark (U+FEFF) that is not at its start. Take it out, or write it as an escape in a quoted text: \"\\ufeff\".",
      call. = FALSE
    )
  }
  if (yaml_marks(b) > most_yaml_marks) {
    stop("The ", what, " file holds more than ", format(most_yaml_marks, big.mark = ","),
      " of the marks : , [ { and - (with a space after it), the most that are read as YAML. Save it as JSON.",
      call. = FALSE
    )
  }
  found <- scan_yaml(b)
  if (found$problem == "deep") too_deep(paste(what, "file"))
  if (found$problem == "nul") stop("The ", if (what == "study") "study file" else what, " holds a character that cannot be stored.", call. = FALSE)
  if (nzchar(found$problem)) stop(unread, "line ", found$line, " holds ", yaml_refused[[found$problem]], call. = FALSE)
  as_utf8(with_tags(bytes, found$add))
}

as_utf8 <- function(bytes) {
  text <- rawToChar(bytes)
  Encoding(text) <- "UTF-8"
  text
}

# For each place, the first place from there on where `hit` is TRUE. The last
# place counts as one, so there always is one.
ahead <- function(hit) {
  hit[length(hit)] <- TRUE
  at <- which(hit)
  rep(at, diff(c(0L, at)))
}

# For each byte, how many backslashes in a row end there.
backslashes <- function(b) {
  i <- seq_along(b)
  i - cummax(ifelse(b == 92L, 0L, i))
}

# Numbers in YAML 1.2 that the yaml package takes for texts. Not looked for
# inside a longer word, so a match starts where a word of digits starts and
# reads it once.
odd_number <- "[-+]?(?:\\.[0-9]++|[0-9]++(?:\\.[0-9]*+)?)[eE][-+]?[0-9]++|0o[0-7]++"

# Whole numbers that one reader takes for the number, one for a text and one for
# a number to the base of 8.
zero_number <- "[-+]?0[0-9]++"

# What with_tags() puts in, by number.
yaml_tags <- c("!!str ", "!!float ")

# One pass over a YAML file, by the rules of its grammar for where a quoted
# text, a block text, a comment and a plain text start and end. Gives
#
# `problem`: a name of yaml_refused, with the `line` it stands on; "deep", for
#   more than max_depth_read levels; "nul", for an escaped NUL in double quotes,
#   where the yaml package would cut the text; or "", for none of these;
# `add`: for each byte the number in yaml_tags of what to put before it, or 0.
#   The yaml package reads a block text of 12 as a number, a << as no text at
#   all, and 1e3 as a text; a tag says what each is.
#
# `b` are the bytes as numbers. A file with an error in it is left for the
# yaml package to refuse: here it only has to come to an end.
scan_yaml <- function(b) {
  n <- length(b)
  b <- c(b, 10L) # so that every line, and every search, has an end
  after <- c(b[-1L], 10L)
  is_break <- b == 10L | b == 13L
  is_white <- is_break | b == 32L | b == 9L
  white_after <- c(is_white[-1L], TRUE)
  white_before <- c(TRUE, is_white[-(n + 1L)])
  bracket <- b %in% c(44L, 91L, 93L, 123L, 125L) # , [ ] { }
  starts <- c(1L, which(is_break[seq_len(n)]) + 1L)
  line_start <- rep(starts, diff(c(starts, n + 2L)))
  # A # after a space starts a comment, and a : before one ends a name.
  mark <- is_break | (b == 35L & white_before) | (b == 58L & white_after)
  escapes <- b == 92L & backslashes(b) %% 2L == 1L

  next_break <- ahead(is_break)
  next_text <- ahead(b != 32L & b != 9L)
  next_solid <- ahead(!is_white)
  next_not_space <- ahead(b != 32L)
  next_single <- ahead(b == 39L)
  next_double <- ahead(b == 34L & !c(FALSE, escapes[-(n + 1L)]))
  next_nul <- ahead(escapes & escaped_nul(b))
  ends_in_block <- ahead(mark)
  ends_in_flow <- ahead(mark | bracket | (b == 58L & c(bracket[-1L], FALSE)))
  text <- rawToChar(as.raw(b))
  # Where a number of this pattern that starts here ends, or 0.
  ends_of <- function(pattern) {
    end <- integer(n + 1L)
    at <- gregexpr(paste0("(?<![-+.0-9A-Za-z])(?:", pattern, ")"), text, perl = TRUE, useBytes = TRUE)[[1L]]
    if (at[[1L]] > 0L) end[at] <- as.integer(at) + attr(at, "match.length")
    end
  }
  number_end <- ends_of(odd_number)
  zero_end <- ends_of(zero_number)
  is_null <- seq_along(b) %in% gregexpr("null|Null|NULL", text, useBytes = TRUE)[[1L]]

  add <- integer(n)
  cols <- integer(max_depth_read + 1L) # the columns of the lists and mappings open by their indent
  k <- 0L # how many are open
  kind <- integer(max_depth_read + 1L) # the brackets open, [ or {
  flow <- 0L # how many are open
  start <- 0L # where the first thing after the last mark on a line stands: a name, if a : follows
  last <- 0L # the mark [ { or , when nothing has come after it yet
  before <- "" # what a : here would make a name of: "merge", for a <<, "null", or "name", for a list or mapping
  before_at <- 0L # where that ends
  begun <- ended <- FALSE # the document
  found <- function(problem, at = i) {
    at <- seq_len(at)
    list(problem = problem, line = sum(is_break[at] & !(b[at] == 13L & after[at] == 10L)) + 1L)
  }
  # Whether --- or ... stands at i, at the start of a line and as a word.
  is_document_mark <- function(i) {
    i + 2L <= n && (b[i] == 45L || b[i] == 46L) && b[i + 1L] == b[i] && b[i + 2L] == b[i] && is_white[i + 3L]
  }

  i <- 1L
  while (i <= n) {
    i <- next_text[i]
    if (i > n) break
    c <- b[i]
    if (is_break[i]) {
      if (flow == 0L) before <- ""
      i <- i + 1L
      next
    }
    if (c == 35L) { # a comment
      i <- next_break[i]
      next
    }
    col <- i - line_start[i]
    if (col == 0L && c == 37L) return(found("percent"))
    if (col == 0L && is_document_mark(i)) {
      if (c == 45L && (begun || ended)) return(found("document"))
      if (c == 45L) begun <- TRUE else ended <- TRUE
      k <- 0L
      i <- i + 3L
      next
    }
    if (ended) return(found("document"))
    begun <- TRUE
    if (flow == 0L) while (k > 0L && cols[k] > col) k <- k - 1L
    named <- before
    before <- ""

    if (c == 63L && (flow > 0L || white_after[i])) return(found("question"))
    if ((c == 58L && flow > 0L) || (white_after[i] && (c == 58L || c == 45L))) { # : -
      if (c == 58L && nzchar(named)) return(found(named, before_at))
      if (flow == 0L) {
        if (c == 58L && start >= line_start[i]) col <- start - line_start[i]
        if (k == 0L || cols[k] < col) {
          k <- k + 1L
          if (k > max_depth_read) return(found("deep"))
          cols[k] <- col
        }
        start <- 0L
      }
      last <- 0L
      i <- i + 1L
      next
    }
    if (c == 44L && flow > 0L) { # ,
      last <- c
      i <- i + 1L
      next
    }
    if (c == 93L || c == 125L) { # ] }
      flow <- max(flow - 1L, 0L)
      last <- 0L
      before <- "name"
      before_at <- i
      i <- i + 1L
      next
    }

    # The yaml package has only R's own words for some of these.
    if (flow > 0L && named == "name") return(found("after"))

    if (flow == 0L && (c == 124L || c == 62L)) { # | >
      # A block text: its lines are those indented more than what holds it.
      add[i] <- 1L
      top <- if (k > 0L) cols[k] else -1L
      need <- 0L
      for (j in i + 1:2) if (j <= n && b[j] >= 49L && b[j] <= 57L) need <- max(top, 0L) + b[j] - 48L
      blank <- 0L
      i <- next_break[i] + 1L
      while (i <= n) {
        j <- next_not_space[i]
        if (is_break[j]) {
          blank <- max(blank, j - i)
          i <- j + 1L
          next
        }
        if (need == 0L) need <- max(j - i, blank, top + 1L, 1L)
        if (j - i < need) break
        i <- next_break[j] + 1L
      }
      next
    }

    if (flow == 0L && start < line_start[i]) start <- i
    is_name <- flow > 0L && kind[flow] == 123L && last > 0L # with or without a : after it
    if (c == 91L || c == 123L) { # [ {
      if (is_name) return(found("name"))
      flow <- flow + 1L
      if (k + flow > max_depth_read) return(found("deep"))
      kind[flow] <- last <- c
      i <- i + 1L
      next
    }
    if (c == 38L) return(found("anchor"))
    if (c == 42L) return(found("alias"))
    if (c == 33L) return(found("tag"))
    from <- i
    last <- 0L
    if (c == 34L) {
      i <- next_double[i + 1L]
      if (next_nul[from] < i) return(found("nul"))
      i <- i + 1L
      next
    }
    if (c == 39L) { # '' stands for one quote
      i <- next_single[i + 1L]
      while (i < n && after[i] == 39L) i <- next_single[i + 2L]
      i <- i + 1L
      next
    }

    # A plain text ends at a mark or a comment, or with the last line that
    # goes on with it.
    one_line <- TRUE
    repeat {
      end <- if (flow > 0L) ends_in_flow[i] else ends_in_block[i]
      if (i == from) first <- end else if (end > i) one_line <- FALSE
      if (!is_break[end]) break
      j <- next_solid[end]
      if (j > n || b[j] == 35L) break
      col <- j - line_start[j]
      if (flow == 0L && col <= (if (k > 0L) cols[k] else -1L)) break
      if (col == 0L && is_document_mark(j)) break
      i <- j
    }
    # The yaml package takes these words for no text, also when a byte of 0x80
    # or more goes on with them.
    word <- if (c == 126L) 1L else if (c == 60L && after[from] == 60L) 2L else if (is_null[from]) 4L else 0L
    if (word == 2L && one_line && next_text[from + 2L] == first) {
      if (is_name) return(found("merge", from))
      before <- "merge"
      before_at <- from
      add[from] <- 1L
    } else if (word %in% c(1L, 4L) && one_line && next_text[from + word] == first) {
      if (is_name) return(found("null", from))
      before <- "null"
      before_at <- from
    } else if (one_line && zero_end[from] > 0L && next_text[zero_end[from]] == first) {
      return(found("zero", from))
    } else if (word > 0L && from + word <= n && b[from + word] >= 0x80L) {
      add[from] <- 1L
    } else if (one_line && number_end[from] > 0L && next_text[number_end[from]] == first) {
      add[from] <- 2L
    }
    i <- max(end, from + 1L)
  }
  list(problem = "", add = add)
}

# Whether the \ at each place escapes a NUL: \0, \x00, \u0000 or \U00000000.
escaped_nul <- function(b) {
  n <- length(b)
  at <- which(b == 92L)
  is0 <- c(b, integer(9L)) == 48L
  zeros <- function(from, count) Reduce(`&`, lapply(seq_len(count) - 1L, function(j) is0[from + j]))
  kind <- c(b, 0L)[at + 1L]
  out <- logical(n)
  out[at] <- kind == 48L | (kind == 120L & zeros(at + 2L, 2L)) | (kind == 117L & zeros(at + 2L, 4L)) | (kind == 85L & zeros(at + 2L, 8L))
  out
}

# The bytes with each tag of yaml_tags put in before the place that asks for it.
with_tags <- function(bytes, add) {
  at <- which(add > 0L)
  tags <- lapply(yaml_tags, charToRaw)[add[at]]
  c(bytes, unlist(tags))[order(c(seq_along(bytes), rep(at - 0.5, lengths(tags))))]
}

# What the plain words of a YAML file stand for: the core schema of YAML 1.2,
# where `yes` is a text and only a decimal number has a sign.
yaml_words <- function(as_written) {
  keep <- function(as) function(x) if (as_written && !grepl(",", x, fixed = TRUE)) structure(x, class = "written", value = as(x)) else as(x)
  odd <- paste0("^(?:", odd_number, ")\\z")
  number <- keep(function(x) {
    if (grepl("^([-+]?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)|0x[0-9A-Fa-f]+)$", x)) return(as.numeric(x))
    if (!grepl(odd, x, perl = TRUE)) return(x)
    if (startsWith(x, "0o")) strtoi(substring(x, 3), 8L) else as.numeric(x)
  })
  word <- keep(function(x) if (x %in% c("true", "True", "TRUE")) TRUE else if (x %in% c("false", "False", "FALSE")) FALSE else x)
  no_number <- keep(function(x) switch(tolower(x), .nan = NaN, .inf = , "+.inf" = Inf, "-.inf" = -Inf, x))
  text <- keep(function(x) x)
  named <- function(as, kinds) stats::setNames(rep(list(as), length(kinds)), kinds)
  c(
    list(seq = as.list),
    named(number, c("int", "int#hex", "int#oct", "float", "float#fix")),
    named(word, c("bool#yes", "bool#no")),
    named(no_number, c("float#nan", "float#inf", "float#neginf")),
    named(text, c(
      "int#base60", "float#base60", "timestamp#ymd", "timestamp#iso8601", "timestamp#spaced",
      "na", "int#na", "float#na", "str#na", "bool#na"
    ))
  )
}

# What yaml_words(as_written = TRUE) kept as it stood, as the values it stands for.
values_of <- function(x) if (is.list(x)) lapply(x, values_of) else if (inherits(x, "written")) attr(x, "value") else x
