# ══════════════════════════════════════════════════════════════════════════════
# 7_SQL_Analyzer.R — the built-in SQL checker behind the Query Optimizer page
# ══════════════════════════════════════════════════════════════════════════════
#
# WHAT IT DOES
#   Reads one SQL statement as plain text, looks for mistakes and slow patterns,
#   and (when the user's goal allows it) returns a revised statement with the
#   safe edits already made.
#
# WHAT IT READS / WRITES
#   Reads:  only the text it is given.
#   Writes: nothing. No file, no log, no network call. The page that uses it
#           promises "nothing leaves this app", so keep it that way.
#
# HOW TO USE IT (from R)
#   source("R/7_SQL_Analyzer.R")
#   result <- analyze_sql("SELECT * FROM t WHERE x = NULL", goal = "may_change")
#   result$findings      # a list of findings, bugs first
#   result$revised_sql   # the statement after the edits that were allowed
#
# This file is plain base R on purpose. It does not need Shiny or any other
# file in R/, so scripts/test_query_optimizer.R can load it on its own.
#
# HOW IT WORKS, IN FOUR STEPS
#   1. sql_tokenize()  cuts the text into tokens: words, numbers, 'strings',
#                      "quoted names", comments and symbols. Every token
#                      remembers where it sat in the text.
#   2. sql_parse()     works out bracket depth and finds each SELECT "block"
#                      (a CTE, a subquery, each side of a UNION) and where its
#                      FROM / WHERE / GROUP BY / ORDER BY / LIMIT start.
#   3. the rules       each rule_...() function looks at the tokens and returns
#                      zero or more findings. A finding may carry an "edit".
#   4. apply_edits()   makes the edits the user's goal allows.
#
#   Rules look at TOKENS, never at the raw text. That is why `'select *'` inside
#   a string, or `-- where` inside a comment, no longer trips a rule.
#
# GOALS (the options the page offers)
#   "identical"   make it faster; output must stay exactly the same
#   "may_change"  make it faster; edits that can change the output are allowed
#   "shrink"      return fewer rows or columns (uses the `shrink` settings)
#   "check_only"  report problems, change no SQL at all
#
# EDIT LEVELS (what each edit is allowed to do to the output)
#   "safe"            cannot change the result
#   "changes_output"  may change the result (the original may be wrong, or a
#                     faster form is not exactly equal)
#   "shrink"          changes the result on purpose, because the user asked
#   goal "identical" applies "safe"; "may_change" applies "safe" and
#   "changes_output"; "shrink" applies "safe" and "shrink"; "check_only"
#   applies nothing. Anything not applied is still shown as a suggestion.


# ── 1. Tokenizer ────────────────────────────────────────────────────────────
# The tokenizer is in two layers.
#
#   tokenize_core(chars)  does the real work on a vector of single characters.
#   sql_tokenize(sql)     calls it, then handles one special case: a function
#                         or procedure whose body is SQL inside a string, such as
#                           CREATE FUNCTION f() ... AS ' SELECT ... '      or
#                           CREATE FUNCTION f() ... AS $$ SELECT ... $$
#                         (every Dolphin function is written like this). Without
#                         that step the whole query would look like one string.
#
# tokenize_core() returns a list of
#   $type, $start, $end   one entry per token: its kind and where it starts and
#                         ends, counted in `chars`. The kinds are "word",
#                         "number", "string", "quoted", "comment", "symbol".
#   $problems             a data frame (pos, id, message) of text-level mistakes:
#                         a string or comment that never closes
tokenize_core <- function(chars) {

  n <- length(chars)

  # What kind of character is each one? Done once for the whole text, because
  # asking one character at a time inside the loop would be much slower.
  is_space <- grepl("[[:space:]]", chars)
  is_alpha <- grepl("[[:alpha:]_]", chars)
  is_alnum <- grepl("[[:alnum:]_$]", chars)
  is_digit <- grepl("[0-9]", chars)

  # There can never be more tokens than characters, so make the vectors that
  # big now and trim them at the end.
  tok_type  <- character(n)
  tok_start <- integer(n)
  tok_end   <- integer(n)
  k <- 0L

  prob_pos  <- integer(0)
  prob_id   <- character(0)
  prob_msg  <- character(0)

  i <- 1L
  while (i <= n) {

    ch <- chars[i]

    # Skip spaces, tabs and newlines.
    if (is_space[i]) {
      i <- i + 1L
      next
    }

    start <- i
    end   <- i
    type  <- "symbol"

    next_ch <- ""
    if (i < n) next_ch <- chars[i + 1L]

    if ((ch == "-" && next_ch == "-") || (ch == "/" && next_ch == "/")) {
      # A line comment: runs to the end of the line.
      type <- "comment"
      j <- i
      while (j <= n && chars[j] != "\n") j <- j + 1L
      end <- j - 1L

    } else if (ch == "/" && next_ch == "*") {
      # A block comment: runs to the closing star-slash.
      type <- "comment"
      j <- i + 2L
      while (j < n && !(chars[j] == "*" && chars[j + 1L] == "/")) j <- j + 1L
      if (j < n) {
        end <- j + 1L
      } else {
        end <- n
        prob_pos  <- c(prob_pos, start)
        prob_id   <- c(prob_id, "unterminated_comment")
        prob_msg  <- c(prob_msg, "A /* comment is opened here but never closed.")
      }

    } else if (ch == "'") {
      # A 'string'. Inside it, '' is a quote and \ escapes the next character.
      type <- "string"
      j <- i + 1L
      closed <- FALSE
      while (j <= n) {
        if (chars[j] == "\\") {
          j <- j + 2L
          next
        }
        if (chars[j] == "'") {
          if (j < n && chars[j + 1L] == "'") {
            j <- j + 2L
            next
          }
          closed <- TRUE
          break
        }
        j <- j + 1L
      }
      if (closed) {
        end <- j
      } else {
        end <- n
        prob_pos  <- c(prob_pos, start)
        prob_id   <- c(prob_id, "unterminated_string")
        prob_msg  <- c(prob_msg, "A string is opened with ' here but never closed.")
      }

    } else if (ch == "\"") {
      # A "quoted name". Inside it, "" is a quote.
      type <- "quoted"
      j <- i + 1L
      closed <- FALSE
      while (j <= n) {
        if (chars[j] == "\"") {
          if (j < n && chars[j + 1L] == "\"") {
            j <- j + 2L
            next
          }
          closed <- TRUE
          break
        }
        j <- j + 1L
      }
      if (closed) {
        end <- j
      } else {
        end <- n
        prob_pos  <- c(prob_pos, start)
        prob_id   <- c(prob_id, "unterminated_quoted_name")
        prob_msg  <- c(prob_msg, "A \"quoted name\" is opened here but never closed.")
      }

    } else if (ch == "$" && next_ch == "$") {
      # A $$ ... $$ string (Snowflake's way of quoting without escapes).
      type <- "string"
      j <- i + 2L
      while (j < n && !(chars[j] == "$" && chars[j + 1L] == "$")) j <- j + 1L
      if (j < n) {
        end <- j + 1L
      } else {
        end <- n
        prob_pos  <- c(prob_pos, start)
        prob_id   <- c(prob_id, "unterminated_string")
        prob_msg  <- c(prob_msg, "A $$ string is opened here but never closed.")
      }

    } else if (is_alpha[i]) {
      # A word: a keyword, a table name, a column name, a function name.
      type <- "word"
      j <- i
      while (j <= n && is_alnum[j]) j <- j + 1L
      end <- j - 1L

    } else if (is_digit[i] || (ch == "." && i < n && is_digit[i + 1L])) {
      # A number such as 12, 3.5 or 1e5.
      type <- "number"
      j <- i
      while (j <= n && (is_digit[j] || chars[j] == ".")) j <- j + 1L
      if (j < n && (chars[j] == "e" || chars[j] == "E")) {
        if (is_digit[j + 1L]) {
          j <- j + 1L
          while (j <= n && is_digit[j]) j <- j + 1L
        } else if (j + 1L < n && (chars[j + 1L] == "+" || chars[j + 1L] == "-") &&
                   is_digit[j + 2L]) {
          j <- j + 2L
          while (j <= n && is_digit[j]) j <- j + 1L
        }
      }
      end <- j - 1L

    } else {
      # A symbol. A few are two characters long and must stay together so a
      # rule never mistakes `<>` for a `<` and a `>`.
      type <- "symbol"
      two <- paste0(ch, next_ch)
      if (two %in% c("::", "<>", "!=", "<=", ">=", "||", "=>")) end <- i + 1L
    }

    k <- k + 1L
    tok_type[k]  <- type
    tok_start[k] <- start
    tok_end[k]   <- end
    i <- end + 1L
  }

  list(
    type  = tok_type[seq_len(k)],
    start = tok_start[seq_len(k)],
    end   = tok_end[seq_len(k)],
    problems = data.frame(pos = prob_pos, id = prob_id, message = prob_msg,
                          stringsAsFactors = FALSE)
  )
}


# Looks for a string that is really SQL: the first string that follows the word
# AS and whose first real word is SELECT or WITH. Returns NULL when there is none,
# otherwise everything needed to splice its tokens into the main list:
#   $quote        "'" or "$$", the way the body is wrapped
#   $string_index which token of `core` is the wrapped string
#   $open_start, $open_end, $close_start, $close_end   where the wrapping quotes sit
#   $type, $start, $end, $text, $problems   the tokens INSIDE the body, with
#                 start/end/pos already translated back to positions in the
#                 original text and $text holding the body as plain SQL
#
# In a '...' body every quote inside is doubled (''prod'' means 'prod'). To read
# the body as ordinary SQL we collapse each '' into one ', but we keep a note of
# where every collapsed character came from, so an edit can still be made in the
# original text.
find_sql_body <- function(chars, core) {

  n <- length(chars)

  for (t in seq_along(core$type)) {
    if (core$type[t] != "string") next

    # The string must come right after the word AS (comments in between are fine).
    p <- t - 1L
    while (p >= 1L && core$type[p] == "comment") p <- p - 1L
    if (p < 1L || core$type[p] != "word") next
    if (toupper(paste(chars[core$start[p]:core$end[p]], collapse = "")) != "AS") next

    s <- core$start[t]
    e <- core$end[t]

    # Which way is the body wrapped, and does the string really close?
    if (chars[s] == "'") {
      quote <- "'"
      open_length <- 1L
      closed <- e > s && chars[e] == "'" && !(s %in% core$problems$pos)
    } else if (s < n && chars[s] == "$" && chars[s + 1L] == "$") {
      quote <- "$$"
      open_length <- 2L
      closed <- e - s >= 3L && chars[e] == "$" && chars[e - 1L] == "$" &&
                !(s %in% core$problems$pos)
    } else {
      next
    }
    if (!closed) next

    first_inside <- s + open_length
    last_inside  <- e - open_length
    if (first_inside > last_inside) next

    # Copy the inside, collapsing '' into ' when the body is '...'-wrapped.
    # kept_char[m] is the m-th character we kept; came_from_start[m] and
    # came_from_end[m] are where it sat in the original text.
    size <- last_inside - first_inside + 1L
    kept_char       <- character(size)
    came_from_start <- integer(size)
    came_from_end   <- integer(size)
    m <- 0L
    q <- first_inside
    while (q <= last_inside) {
      m <- m + 1L
      kept_char[m]       <- chars[q]
      came_from_start[m] <- q
      if (quote == "'" && chars[q] == "'" && q < last_inside && chars[q + 1L] == "'") {
        came_from_end[m] <- q + 1L
        q <- q + 2L
      } else {
        came_from_end[m] <- q
        q <- q + 1L
      }
    }
    kept_char       <- kept_char[seq_len(m)]
    came_from_start <- came_from_start[seq_len(m)]
    came_from_end   <- came_from_end[seq_len(m)]

    inner <- tokenize_core(kept_char)
    inner_real <- which(inner$type != "comment")
    if (length(inner_real) == 0) next
    first_word <- toupper(paste(kept_char[inner$start[inner_real[1]]:inner$end[inner_real[1]]],
                                collapse = ""))
    if (!(first_word %in% c("SELECT", "WITH"))) next

    inner_sql <- paste(kept_char, collapse = "")
    return(list(
      quote = quote, string_index = t,
      open_start = s, open_end = s + open_length - 1L,
      close_start = e - open_length + 1L, close_end = e,
      type  = inner$type,
      start = came_from_start[inner$start],
      end   = came_from_end[inner$end],
      text  = substring(inner_sql, inner$start, inner$end),
      problems = data.frame(pos = came_from_start[inner$problems$pos],
                            id = inner$problems$id, message = inner$problems$message,
                            stringsAsFactors = FALSE)
    ))
  }

  NULL
}


# Cuts SQL text into tokens. Returns a list with three parts:
#   $tokens    a data frame, one row per token, with the columns
#                text   the token as SQL (for a '...'-wrapped body the doubled
#                       quotes are collapsed, so ''prod'' reads as 'prod')
#                type   "word", "number", "string", "quoted", "comment", "symbol"
#                upper  the text in capitals for words (so KEYWORD tests are
#                       easy), empty for every other type
#                start, end   character positions in the ORIGINAL text
#                line   line number in the original text, starting at 1
#   $problems  a data frame of things that are wrong at the text level
#              (a string or comment that never closes): pos, line, id, message
#   $body_quote  "" for an ordinary query; "'" or "$$" when the SQL was found
#                inside a CREATE FUNCTION-style body (see find_sql_body)
#
# The quotes that wrap such a body are kept as tokens of type "comment", so the
# rules never see them but the text positions still add up.
sql_tokenize <- function(sql) {

  chars <- strsplit(sql, "")[[1]]
  n     <- length(chars)
  core  <- tokenize_core(chars)

  tok_type  <- core$type
  tok_start <- core$start
  tok_end   <- core$end
  tok_text  <- character(0)
  if (length(tok_type) > 0) tok_text <- substring(sql, tok_start, tok_end)
  problems  <- core$problems
  body_quote <- ""

  body <- find_sql_body(chars, core)
  if (!is.null(body)) {
    body_quote <- body$quote
    t <- body$string_index
    before <- seq_len(t - 1L)
    after  <- rep(TRUE, length(tok_type))
    after[seq_len(t)] <- FALSE
    after <- which(after)

    tok_type  <- c(tok_type[before], "comment", body$type, "comment", tok_type[after])
    tok_start <- c(tok_start[before], body$open_start, body$start, body$close_start,
                   tok_start[after])
    tok_end   <- c(tok_end[before], body$open_end, body$end, body$close_end,
                   tok_end[after])
    tok_text  <- c(tok_text[before],
                   substring(sql, body$open_start, body$open_end),
                   body$text,
                   substring(sql, body$close_start, body$close_end),
                   tok_text[after])
    problems  <- rbind(problems, body$problems)
  }

  k <- length(tok_type)
  if (k == 0) {
    return(list(
      tokens = data.frame(text = character(0), type = character(0),
                          upper = character(0), start = integer(0),
                          end = integer(0), line = integer(0),
                          stringsAsFactors = FALSE),
      problems = data.frame(pos = integer(0), line = integer(0),
                            id = character(0), message = character(0),
                            stringsAsFactors = FALSE),
      body_quote = body_quote
    ))
  }

  # Line number of every character = 1 + how many newlines come before it.
  line_of_char <- cumsum(c(0, chars[-n] == "\n")) + 1

  tok_upper <- rep("", k)
  is_word_token <- tok_type == "word"
  tok_upper[is_word_token] <- toupper(tok_text[is_word_token])

  tokens <- data.frame(
    text  = tok_text,
    type  = tok_type,
    upper = tok_upper,
    start = tok_start,
    end   = tok_end,
    line  = as.integer(line_of_char[tok_start]),
    stringsAsFactors = FALSE
  )

  problems$line <- as.integer(line_of_char[problems$pos])
  problems <- problems[, c("pos", "line", "id", "message"), drop = FALSE]

  list(tokens = tokens, problems = problems, body_quote = body_quote)
}


# ── 2. Parsing: statement, bracket depth, SELECT blocks ──────────────────────
# Turns SQL text into what the rules need. Returns a list:
#   $code        the tokens WITHOUT comments, plus two more columns
#                  depth    how many ( ) the token sits inside (the ( and ) of a
#                           pair carry the OUTSIDE depth, the tokens between
#                           them carry one more)
#                  partner  for a bracket, the row number of its other half
#   $blocks      one entry per SELECT (see sql_find_blocks)
#   $problems    data frame of text-level and bracket problems
#   $ok          FALSE when brackets or quotes are broken, so the rules would be
#                guessing; the caller then reports only the problems
#   $extra_statements   TRUE if there was more SQL after the first `;`
#   $statement_sql      the first statement's text, from its first token to its
#                       last, without the trailing `;`
#   $statement_start, $statement_end   where that statement sits in the text
#   $body_quote         "" for a plain query, or "'" / "$$" when the SQL was
#                       inside a CREATE FUNCTION ... AS '...' body
sql_parse <- function(sql) {

  tokenized <- sql_tokenize(sql)
  tokens    <- tokenized$tokens
  problems  <- tokenized$problems

  # Comments matter for the text, but a rule must never see them.
  code <- tokens[tokens$type != "comment", , drop = FALSE]
  rownames(code) <- NULL

  # Only the first statement is analysed. Everything after the first `;` is left
  # exactly as the user wrote it.
  extra_statements <- FALSE
  semicolons <- which(code$type == "symbol" & code$text == ";")
  if (length(semicolons) > 0) {
    first_semicolon <- semicolons[1]
    if (first_semicolon < nrow(code)) extra_statements <- TRUE
    semicolon_start <- code$start[first_semicolon]
    code <- code[seq_len(first_semicolon - 1L), , drop = FALSE]
    # A problem that sits after the `;` belongs to a statement we are not reading.
    problems <- problems[problems$pos < semicolon_start, , drop = FALSE]
  }

  n <- nrow(code)

  # Bracket depth and bracket partners, in one pass with a stack.
  depth   <- integer(n)
  partner <- integer(n)
  current <- 0L
  stack   <- integer(0)

  for (i in seq_len(n)) {
    is_symbol <- code$type[i] == "symbol"
    if (is_symbol && code$text[i] == "(") {
      depth[i] <- current
      stack    <- c(stack, i)
      current  <- current + 1L
    } else if (is_symbol && code$text[i] == ")") {
      if (length(stack) == 0) {
        depth[i] <- 0L
        problems <- rbind(problems, data.frame(
          pos = code$start[i], line = code$line[i], id = "extra_close_bracket",
          message = "This ) has no matching ( before it.",
          stringsAsFactors = FALSE))
      } else {
        current   <- current - 1L
        depth[i]  <- current
        open_at   <- stack[length(stack)]
        stack     <- stack[-length(stack)]
        partner[i]       <- open_at
        partner[open_at] <- i
      }
    } else {
      depth[i] <- current
    }
  }

  for (open_at in stack) {
    problems <- rbind(problems, data.frame(
      pos = code$start[open_at], line = code$line[open_at],
      id = "unclosed_bracket",
      message = "This ( is never closed.",
      stringsAsFactors = FALSE))
  }

  code$depth   <- depth
  code$partner <- partner

  statement_sql <- ""
  if (n > 0) statement_sql <- substr(sql, code$start[1], code$end[n])

  list(
    code             = code,
    blocks           = if (nrow(problems) == 0) sql_find_blocks(code) else list(),
    problems         = problems,
    ok               = nrow(problems) == 0,
    extra_statements = extra_statements,
    statement_sql    = statement_sql,
    statement_start  = if (n > 0) code$start[1] else 0L,
    statement_end    = if (n > 0) code$end[n] else 0L,
    body_quote       = tokenized$body_quote
  )
}


# Finds every SELECT block. A block runs from its SELECT up to (not including)
# the first of: the bracket that closes it, a UNION / INTERSECT / EXCEPT / MINUS
# at its own depth, or the end of the statement.
#
# Each block is a list with:
#   select_i, end_i   row numbers (in `code`) of its SELECT and its last token
#   depth             bracket depth of the SELECT (0 = the outermost query)
#   from_i, where_i, group_i, having_i, qualify_i, order_i, limit_i
#                     row number where that clause starts, or 0 if it is absent.
#                     limit_i covers LIMIT, FETCH and OFFSET.
#   has_top           TRUE for `SELECT TOP n ...`
#
# Only tokens at the block's OWN depth count. That is how an ORDER BY inside
# OVER (...) or a FROM inside EXTRACT(year FROM d) is ignored.
sql_find_blocks <- function(code) {

  blocks <- list()
  n <- nrow(code)
  set_words <- c("UNION", "INTERSECT", "EXCEPT", "MINUS")

  for (i in seq_len(n)) {
    if (code$upper[i] != "SELECT") next

    d <- code$depth[i]

    # Walk forward to find where this block ends.
    j <- i + 1L
    while (j <= n) {
      if (code$depth[j] < d) break
      if (code$depth[j] == d && code$upper[j] %in% set_words) break
      j <- j + 1L
    }
    end_i <- j - 1L

    from_i <- 0L; where_i <- 0L; group_i <- 0L; having_i <- 0L
    qualify_i <- 0L; order_i <- 0L; limit_i <- 0L

    for (k in i:end_i) {
      if (code$depth[k] != d) next
      word <- code$upper[k]
      next_word <- ""
      if (k < n) next_word <- code$upper[k + 1L]
      previous_word <- ""
      if (k > 1) previous_word <- code$upper[k - 1L]

      # `a IS DISTINCT FROM b` has a FROM that does not start a clause.
      if (word == "FROM"    && from_i == 0L && previous_word != "DISTINCT") from_i <- k
      if (word == "WHERE"   && where_i == 0L)   where_i   <- k
      if (word == "GROUP"   && group_i == 0L && next_word == "BY") group_i <- k
      if (word == "HAVING"  && having_i == 0L)  having_i  <- k
      if (word == "QUALIFY" && qualify_i == 0L) qualify_i <- k
      if (word == "ORDER"   && order_i == 0L && next_word == "BY") order_i <- k
      if ((word == "LIMIT" || word == "FETCH" || word == "OFFSET") && limit_i == 0L) {
        limit_i <- k
      }
    }

    # SELECT TOP n, or SELECT DISTINCT TOP n.
    after_select <- i + 1L
    if (after_select <= end_i && code$upper[after_select] %in% c("DISTINCT", "ALL")) {
      after_select <- after_select + 1L
    }
    has_top <- after_select <= end_i && code$upper[after_select] == "TOP"

    blocks[[length(blocks) + 1L]] <- list(
      select_i = i, end_i = end_i, depth = d,
      from_i = from_i, where_i = where_i, group_i = group_i,
      having_i = having_i, qualify_i = qualify_i, order_i = order_i,
      limit_i = limit_i, has_top = has_top
    )
  }

  blocks
}


# Where does the clause that starts at row `clause_i` end? It ends just before
# the next clause of the same block, or at the block's last token.
block_clause_end <- function(block, clause_i) {
  starts <- c(block$from_i, block$where_i, block$group_i, block$having_i,
              block$qualify_i, block$order_i, block$limit_i)
  later  <- starts[starts > clause_i]
  if (length(later) == 0) return(block$end_i)
  min(later) - 1L
}


# The text of tokens first_i..last_i, shortened to one line for display.
sql_snippet <- function(sql, code, first_i, last_i, max_chars = 90) {
  text <- substr(sql, code$start[first_i], code$end[last_i])
  text <- gsub("[[:space:]]+", " ", text)
  if (nchar(text) > max_chars) {
    text <- paste0(substr(text, 1, max_chars - 3), "...")
  }
  text
}


# ── Findings ────────────────────────────────────────────────────────────────
# One finding is a plain list. Fields:
#   id              short name of the rule, used by tests
#   kind            "bug", "speed" or "tidy"
#   title, why, fix plain-words text for the page
#   line, snippet   where it is, and the SQL there
#   changes_output  "no", "maybe" or "yes": could acting on it change the result?
#   edit            NULL, or list(start, end, text, level) — see EDIT LEVELS above
#   applied         set later: was the edit made?
make_finding <- function(id, kind, title, why, fix, line, snippet,
                         changes_output = "no", edit = NULL) {
  list(
    id = id, kind = kind, title = title, why = why, fix = fix,
    line = line, snippet = snippet,
    changes_output = changes_output, edit = edit, applied = FALSE
  )
}


# ── 3. Rules ────────────────────────────────────────────────────────────────
# Every rule has the same shape: rule_name(sql, parsed) returns a list of
# findings (an empty list when there is nothing to report).

# Is token row `i` inside any SELECT block?
inside_a_block <- function(parsed, i) {
  for (block in parsed$blocks) {
    if (i >= block$select_i && i <= block$end_i) return(TRUE)
  }
  FALSE
}

# `x = NULL` and `x <> NULL` are never true, because NULL means "unknown".
# They are only a mistake inside a query (WHERE, ON, CASE WHEN ...). An
# `UPDATE t SET c = NULL` is a normal assignment and is left alone, which is why
# the token must sit inside a SELECT block.
rule_equals_null <- function(sql, parsed) {

  code  <- parsed$code
  n     <- nrow(code)
  found <- list()

  for (i in seq_len(max(n - 1L, 0L))) {
    if (code$type[i] != "symbol") next
    operator <- code$text[i]
    if (!(operator %in% c("=", "<>", "!="))) next
    if (code$upper[i + 1L] != "NULL") next
    if (!inside_a_block(parsed, i)) next

    if (operator == "=") {
      replacement <- "IS NULL"
    } else {
      replacement <- "IS NOT NULL"
    }

    # `x=NULL` has no space before the =, and `xIS NULL` would be a new word.
    # So add one space in that case.
    char_before <- substr(sql, code$start[i] - 1L, code$start[i] - 1L)
    if (!grepl("[[:space:]]", char_before)) replacement <- paste0(" ", replacement)

    found[[length(found) + 1L]] <- make_finding(
      id      = "equals_null",
      kind    = "bug",
      title   = paste0("`", operator, " NULL` is never true"),
      why     = paste("In SQL, NULL means \"unknown\", so comparing anything to it with",
                      "`=` gives unknown, not true. The condition quietly matches no rows."),
      fix     = if (operator == "=") "Use `IS NULL`." else "Use `IS NOT NULL`.",
      line    = code$line[i],
      snippet = sql_snippet(sql, code, max(i - 1L, 1L), i + 1L),
      changes_output = "yes",
      edit    = list(start = code$start[i], end = code$end[i + 1L],
                     text = replacement, level = "changes_output")
    )
  }

  found
}


# ── Helpers the rules share ─────────────────────────────────────────────────

# Functions that collapse many rows into one value.
AGGREGATE_FUNCTIONS <- c(
  "COUNT", "SUM", "AVG", "MIN", "MAX", "MEDIAN", "LISTAGG", "ARRAY_AGG",
  "STDDEV", "STDDEV_POP", "STDDEV_SAMP", "VARIANCE", "VAR_POP", "VAR_SAMP",
  "ANY_VALUE", "COUNT_IF", "BOOLOR_AGG", "BOOLAND_AGG", "APPROX_COUNT_DISTINCT",
  "HLL", "OBJECT_AGG", "MODE", "PERCENTILE_CONT", "PERCENTILE_DISC",
  "STRING_AGG", "CORR", "COVAR_POP", "COVAR_SAMP"
)

# Words that look like column names but are constants.
CONSTANT_WORDS <- c(
  "NULL", "TRUE", "FALSE", "CURRENT_DATE", "CURRENT_TIMESTAMP", "CURRENT_TIME",
  "CURRENT_USER", "CURRENT_ROLE", "CURRENT_WAREHOUSE", "CURRENT_DATABASE",
  "CURRENT_SCHEMA", "LOCALTIMESTAMP", "LOCALTIME", "SYSDATE"
)

# Words that can follow a table name but are NOT an alias for it.
NOT_ALIAS_WORDS <- c(
  "ON", "USING", "WHERE", "GROUP", "HAVING", "QUALIFY", "ORDER", "LIMIT",
  "FETCH", "OFFSET", "UNION", "INTERSECT", "EXCEPT", "MINUS", "JOIN", "INNER",
  "LEFT", "RIGHT", "FULL", "CROSS", "NATURAL", "OUTER", "LATERAL", "WINDOW",
  "SAMPLE", "TABLESAMPLE", "PIVOT", "UNPIVOT", "MATCH_RECOGNIZE", "AT",
  "BEFORE", "CHANGES", "WHEN", "SET"
)

# The row numbers a..b, or none at all if b is before a.
rows_between <- function(a, b) {
  if (a > b) return(integer(0))
  seq(a, b)
}

# A table alias written in capitals without any "double quotes", so that
# `Orders`, `ORDERS` and `"orders"` compare as the same name.
clean_alias <- function(text) {
  toupper(gsub("\"", "", text, fixed = TRUE))
}

# Is token `i` the name of an aggregate function being called, e.g. SUM( ?
# A window use such as SUM(x) OVER (...) does not count: it keeps every row.
is_plain_aggregate <- function(code, i) {
  n <- nrow(code)
  if (!(code$upper[i] %in% AGGREGATE_FUNCTIONS)) return(FALSE)
  if (i >= n || code$text[i + 1L] != "(") return(FALSE)
  close_i <- code$partner[i + 1L]
  if (close_i == 0L) return(FALSE)
  if (close_i < n && code$upper[close_i + 1L] == "OVER") return(FALSE)
  TRUE
}

# Is token `i` inside a SELECT that sits INSIDE `block` (a subquery)?
inside_nested_block <- function(parsed, block, i) {
  for (other in parsed$blocks) {
    if (other$select_i == block$select_i) next
    if (other$select_i > block$select_i && other$end_i <= block$end_i &&
        i >= other$select_i && i <= other$end_i) return(TRUE)
  }
  FALSE
}

# Does tokens a..b of `block` contain an aggregate call, ignoring subqueries?
range_has_aggregate <- function(parsed, block, a, b) {
  for (i in rows_between(a, b)) {
    if (is_plain_aggregate(parsed$code, i) && !inside_nested_block(parsed, block, i)) {
      return(TRUE)
    }
  }
  FALSE
}

# Splits a block's select list into items. Returns a list of c(first, last)
# row numbers, one per item. Only commas at the block's own depth separate
# items, so the commas inside COALESCE(a, b) are left alone.
select_items <- function(code, block) {
  items <- list()
  a <- block$select_i + 1L
  while (a <= block$end_i && code$upper[a] %in% c("DISTINCT", "ALL")) a <- a + 1L
  if (a <= block$end_i && code$upper[a] == "TOP") a <- a + 2L     # TOP n
  b <- block_clause_end(block, block$select_i)

  first <- a
  for (k in rows_between(a, b)) {
    if (code$depth[k] == block$depth && code$text[k] == ",") {
      if (k > first) items[[length(items) + 1L]] <- c(first, k - 1L)
      first <- k + 1L
    }
  }
  if (first <= b) items[[length(items) + 1L]] <- c(first, b)
  items
}

# Reads one table reference that starts at row `i` (the thing after FROM, JOIN
# or a comma) and works out its alias. Handles:  schema.table [AS] alias,
# (SELECT ...) alias, TABLE(fn(...)) alias, LATERAL FLATTEN(...) alias.
# Returns list(alias, last_i, is_function, is_subquery). The alias is capitals,
# or "" when we cannot tell. A table with no alias is known by its own name.
read_table_reference <- function(code, i, limit) {

  none <- list(alias = "", last_i = i, is_function = FALSE, is_subquery = FALSE,
               name = "", qualified = FALSE)
  if (i > limit) return(none)

  j <- i
  is_function <- FALSE
  is_subquery <- FALSE
  name <- ""
  qualified <- FALSE     # TRUE for schema.table, FALSE for a bare name

  # `JOIN LATERAL FLATTEN(...)` needs no ON clause, so remember it is special.
  if (code$upper[j] == "LATERAL") {
    is_function <- TRUE
    j <- j + 1L
    if (j > limit) return(none)
  }

  if (code$text[j] == "(") {
    close_i <- code$partner[j]
    if (close_i == 0L || close_i > limit) return(none)
    is_subquery <- TRUE
    j <- close_i
  } else if (code$type[j] %in% c("word", "quoted")) {
    name <- code$text[j]
    # Follow dots: database.schema.table
    while (j + 2L <= limit && code$text[j + 1L] == "." &&
           code$type[j + 2L] %in% c("word", "quoted")) {
      j <- j + 2L
      name <- code$text[j]
      qualified <- TRUE
    }
    # A name followed by ( is a function used as a table, e.g. TABLE(...).
    if (j + 1L <= limit && code$text[j + 1L] == "(" && code$partner[j + 1L] > 0L) {
      is_function <- TRUE
      j <- code$partner[j + 1L]
    }
  } else {
    return(none)
  }

  alias <- ""
  k <- j + 1L
  if (k <= limit && code$upper[k] == "AS") k <- k + 1L
  if (k <= limit && code$type[k] %in% c("word", "quoted") &&
      !(code$upper[k] %in% NOT_ALIAS_WORDS)) {
    alias <- code$text[k]
    j <- k
  } else if (!is_function && !is_subquery) {
    alias <- name
  }

  list(alias = clean_alias(alias), last_i = j,
       is_function = is_function, is_subquery = is_subquery,
       name = clean_alias(name), qualified = qualified)
}

# Lists every table in a block's FROM clause, in order, with how it was joined.
# Each entry has:
#   kind          "FROM" (the first table), "JOIN" or "COMMA" (FROM a, b)
#   join_type     "INNER", "LEFT", "RIGHT", "FULL", "CROSS" or "NATURAL"
#                 (empty for the first table and for commas)
#   join_start_i  row of the first join word (the LEFT in LEFT OUTER JOIN)
#   join_i        row of the JOIN word
#   first_i, last_i   rows of the table reference itself
#   alias, is_function, is_subquery, name, qualified   from read_table_reference()
#   on_i          row of its ON or USING, or 0 if it has none
table_references <- function(parsed, block) {

  code <- parsed$code
  refs <- list()
  if (block$from_i == 0L) return(refs)

  d     <- block$depth
  limit <- block_clause_end(block, block$from_i)
  join_words <- c("JOIN", "INNER", "LEFT", "RIGHT", "FULL", "CROSS", "NATURAL")

  cur_kind       <- "FROM"
  cur_type       <- ""
  cur_join_start <- block$from_i
  cur_join_i     <- block$from_i
  start_i        <- block$from_i + 1L

  while (start_i <= limit) {

    ref <- read_table_reference(code, start_i, limit)

    # Look ahead for this table's ON/USING and for where the next table starts.
    on_i       <- 0L
    next_start <- limit + 1L
    next_kind  <- ""
    next_type  <- ""
    next_join_start <- 0L
    next_join_i     <- 0L

    k <- ref$last_i + 1L
    while (k <= limit) {
      if (code$depth[k] == d) {
        word <- code$upper[k]
        if ((word == "ON" || word == "USING") && on_i == 0L) on_i <- k

        if (code$text[k] == ",") {
          next_kind <- "COMMA"
          next_join_start <- k
          next_join_i     <- k
          next_start      <- k + 1L
          break
        }

        starts_a_join <- word %in% join_words
        # LEFT(name, 3) is a function, not the start of a LEFT JOIN.
        if (starts_a_join && word != "JOIN" && k < nrow(code) &&
            code$text[k + 1L] == "(") starts_a_join <- FALSE

        if (starts_a_join) {
          m <- k
          type_word <- ""
          while (m <= limit && code$upper[m] != "JOIN") {
            if (type_word == "" && code$upper[m] %in% join_words) type_word <- code$upper[m]
            m <- m + 1L
          }
          if (m > limit) break      # no JOIN word found: malformed, stop here
          if (type_word == "" || type_word == "JOIN") type_word <- "INNER"
          next_kind       <- "JOIN"
          next_type       <- type_word
          next_join_start <- k
          next_join_i     <- m
          next_start      <- m + 1L
          break
        }
      }
      k <- k + 1L
    }

    refs[[length(refs) + 1L]] <- list(
      kind = cur_kind, join_type = cur_type,
      join_start_i = cur_join_start, join_i = cur_join_i,
      first_i = start_i, last_i = ref$last_i,
      alias = ref$alias, is_function = ref$is_function,
      is_subquery = ref$is_subquery, name = ref$name, qualified = ref$qualified,
      on_i = on_i
    )

    cur_kind       <- next_kind
    cur_type       <- next_type
    cur_join_start <- next_join_start
    cur_join_i     <- next_join_i
    start_i        <- next_start
  }

  refs
}


# ── More bug rules ──────────────────────────────────────────────────────────

# `NOT IN (SELECT ...)` quietly returns nothing when the subquery produces even
# one NULL. We cannot see the data, so we warn rather than rewrite.
rule_not_in_subquery <- function(sql, parsed) {

  code  <- parsed$code
  n     <- nrow(code)
  found <- list()

  for (i in seq_len(max(n - 3L, 0L))) {
    if (code$upper[i] != "NOT" || code$upper[i + 1L] != "IN") next
    if (code$text[i + 2L] != "(" || code$upper[i + 3L] != "SELECT") next

    found[[length(found) + 1L]] <- make_finding(
      id    = "not_in_subquery",
      kind  = "bug",
      title = "`NOT IN (subquery)` returns nothing if the subquery has a NULL",
      why   = paste("If even one value the subquery returns is NULL, `NOT IN` is never",
                    "true for any row, so the whole query returns zero rows. This only",
                    "shows up when the data happens to contain a NULL."),
      fix   = paste("Use `NOT EXISTS (SELECT 1 FROM ... WHERE ...)`, or add",
                    "`WHERE the_column IS NOT NULL` inside the subquery."),
      line  = code$line[i],
      snippet = sql_snippet(sql, code, i, i + 3L),
      changes_output = "maybe"
    )
  }

  found
}


# A LEFT JOIN is used to keep rows that have no match. A WHERE condition on the
# joined table throws those rows away again (NULL = 1 is never true), so the
# LEFT JOIN behaves exactly like an INNER JOIN. Either that is what was meant
# (then say INNER JOIN) or the condition belongs in the ON clause.
#
# Only the plain case is reported: a condition that starts with `alias.column`,
# follows WHERE or AND, and is a comparison that NULL can never satisfy. An OR
# anywhere in the WHERE makes this too hard to judge, so such queries are skipped.
#
# The edit LEFT JOIN -> INNER JOIN is "safe": it returns exactly the same rows.
rule_left_join_filtered <- function(sql, parsed) {

  code  <- parsed$code
  n     <- nrow(code)
  found <- list()
  comparisons <- c("=", "<>", "!=", "<", ">", "<=", ">=")

  for (block in parsed$blocks) {
    if (block$where_i == 0L) next
    d <- block$depth
    where_rows <- rows_between(block$where_i + 1L, block_clause_end(block, block$where_i))

    has_or <- FALSE
    for (k in where_rows) {
      if (code$depth[k] == d && code$upper[k] == "OR") has_or <- TRUE
    }
    if (has_or) next

    for (ref in table_references(parsed, block)) {
      if (ref$kind != "JOIN" || ref$join_type != "LEFT" || ref$alias == "") next

      filtered_at <- 0L
      for (k in where_rows) {
        if (filtered_at > 0L) break
        if (code$depth[k] != d) next
        if (k + 3L > n) next
        if (!(code$type[k] %in% c("word", "quoted"))) next
        if (clean_alias(code$text[k]) != ref$alias) next
        if (code$text[k + 1L] != ".") next
        if (!(code$upper[k - 1L] %in% c("WHERE", "AND"))) next

        after_column <- k + 3L
        op_text  <- code$text[after_column]
        op_word  <- code$upper[after_column]
        rejects_null <- op_text %in% comparisons ||
                        op_word %in% c("LIKE", "ILIKE", "IN", "BETWEEN")
        # `NOT IN (...)`, `NOT LIKE ...` and so on drop the empty rows too.
        if (op_word == "NOT" && after_column + 1L <= n &&
            code$upper[after_column + 1L] %in% c("IN", "LIKE", "ILIKE", "BETWEEN")) {
          rejects_null <- TRUE
        }
        # `IS NOT NULL` also drops the empty rows (but `IS NULL` is the
        # classic "find rows with no match" and is fine).
        if (op_word == "IS" && after_column + 2L <= n &&
            code$upper[after_column + 1L] == "NOT" &&
            code$upper[after_column + 2L] == "NULL") {
          rejects_null <- TRUE
        }
        if (rejects_null) filtered_at <- k
      }
      if (filtered_at == 0L) next

      found[[length(found) + 1L]] <- make_finding(
        id    = "left_join_filtered",
        kind  = "bug",
        title = paste0("This LEFT JOIN acts like an INNER JOIN (the WHERE filters `",
                       tolower(ref$alias), "`)"),
        why   = paste("A LEFT JOIN keeps rows that have no match, filling the joined",
                      "columns with NULL. The WHERE condition on that table is never true",
                      "for NULL, so those rows are thrown away again."),
        fix   = paste("If you only want matching rows, write INNER JOIN (done for you",
                      "when the goal allows). If you want to keep unmatched rows, move",
                      "the condition from WHERE into the ON clause."),
        line  = code$line[ref$join_start_i],
        snippet = sql_snippet(sql, code, ref$join_start_i, min(filtered_at + 5L, n)),
        changes_output = "no",
        edit  = list(start = code$start[ref$join_start_i], end = code$end[ref$join_i],
                     text = "INNER JOIN", level = "safe")
      )
    }
  }

  found
}


# A JOIN with no ON or USING pairs every row with every row. Same for a comma
# join (FROM a, b) when the WHERE never compares the tables with `=`.
# CROSS JOIN is deliberate and NATURAL JOIN matches by itself; both are skipped,
# and so is anything using a table function, which needs no ON.
rule_cartesian_join <- function(sql, parsed) {

  code  <- parsed$code
  found <- list()

  for (block in parsed$blocks) {
    d <- block$depth
    for (ref in table_references(parsed, block)) {
      if (ref$is_function) next

      problem <- FALSE
      if (ref$kind == "JOIN" && !(ref$join_type %in% c("CROSS", "NATURAL")) &&
          ref$on_i == 0L) {
        problem <- TRUE
      }
      if (ref$kind == "COMMA") {
        has_equals <- FALSE
        if (block$where_i > 0L) {
          where_rows <- rows_between(block$where_i + 1L,
                                     block_clause_end(block, block$where_i))
          for (k in where_rows) {
            if (code$depth[k] == d && code$text[k] == "=") has_equals <- TRUE
          }
        }
        problem <- !has_equals
      }
      if (!problem) next

      found[[length(found) + 1L]] <- make_finding(
        id    = "cartesian_join",
        kind  = "bug",
        title = "Two tables are joined without a condition",
        why   = paste("With no ON (or no `=` in the WHERE for a comma join), every row of",
                      "one table is paired with every row of the other. 1,000 rows joined",
                      "to 1,000 rows gives 1,000,000 rows."),
        fix   = paste("Add the matching columns, e.g. `JOIN b ON b.id = a.id`.",
                      "If a cross join is really what you want, write CROSS JOIN."),
        line  = code$line[ref$join_i],
        snippet = sql_snippet(sql, code, ref$first_i, ref$last_i),
        changes_output = "yes"
      )
    }
  }

  found
}


# LIMIT n (or TOP n) without ORDER BY returns an arbitrary n rows, and a
# different set can come back next time. Not reported when:
#   - it is a plain preview of one table (no WHERE, no GROUP BY, no join),
#   - the limit is 0 (people use it to look at the column names), or
#   - the SELECT is a single aggregate row, where there is nothing to order.
rule_limit_without_order <- function(sql, parsed) {

  code  <- parsed$code
  found <- list()

  for (block in parsed$blocks) {
    wants_rows <- block$limit_i > 0L || block$has_top
    if (!wants_rows || block$order_i > 0L) next

    limit_word_i <- block$limit_i
    if (limit_word_i == 0L) limit_word_i <- block$select_i + 1L
    next_text <- ""
    if (limit_word_i < nrow(code)) next_text <- code$text[limit_word_i + 1L]
    if (next_text == "0") next

    refs <- table_references(parsed, block)
    is_plain_preview <- block$depth == 0L && block$where_i == 0L &&
                        block$group_i == 0L && length(refs) <= 1L
    if (is_plain_preview) next

    select_end <- block_clause_end(block, block$select_i)
    is_single_aggregate_row <- block$group_i == 0L &&
      range_has_aggregate(parsed, block, block$select_i + 1L, select_end)
    if (is_single_aggregate_row) next

    found[[length(found) + 1L]] <- make_finding(
      id    = "limit_without_order",
      kind  = "bug",
      title = "LIMIT without ORDER BY gives an arbitrary set of rows",
      why   = paste("SQL does not promise any order unless you ask for one, so the rows you",
                    "get can change from run to run. That is fine for a quick look, but",
                    "not for \"the top 10\" or \"the latest\"."),
      fix   = "Add an ORDER BY that says which rows you want first.",
      line  = code$line[limit_word_i],
      snippet = sql_snippet(sql, code, limit_word_i, min(limit_word_i + 1L, nrow(code))),
      changes_output = "no"
    )
  }

  found
}


# An aggregate such as COUNT(*) or SUM(x) in the WHERE clause is an error:
# WHERE runs before rows are grouped. The condition belongs in HAVING.
rule_aggregate_in_where <- function(sql, parsed) {

  code  <- parsed$code
  found <- list()

  for (block in parsed$blocks) {
    if (block$where_i == 0L) next
    where_rows <- rows_between(block$where_i + 1L, block_clause_end(block, block$where_i))
    for (i in where_rows) {
      if (!is_plain_aggregate(code, i)) next
      if (inside_nested_block(parsed, block, i)) next    # e.g. x > (SELECT MAX(y) ...)

      found[[length(found) + 1L]] <- make_finding(
        id    = "aggregate_in_where",
        kind  = "bug",
        title = paste0("`", code$upper[i], "(...)` cannot be used in WHERE"),
        why   = paste("WHERE is applied to single rows before anything is grouped, so it",
                      "cannot see totals. Snowflake rejects the query."),
        fix   = "Move this condition to a HAVING clause after GROUP BY.",
        line  = code$line[i],
        snippet = sql_snippet(sql, code, i, code$partner[i + 1L]),
        changes_output = "yes"
      )
      break      # one report per WHERE is enough
    }
  }

  found
}


# Is rows a..b of `code` just one plain column name, optionally with a table
# prefix and an alias?  a, t.a, a AS x, t.a x  are; a + 1, UPPER(a), 'x', * are not.
is_bare_column <- function(code, a, b) {

  # Is token `i` a name (and not something like NULL or CURRENT_DATE)?
  is_name <- function(i) {
    code$type[i] %in% c("word", "quoted") && !(code$upper[i] %in% CONSTANT_WORDS)
  }

  # Step 1: the column part. Either one token (a) or three (t . a).
  column_end <- a
  if (b - a >= 2L && code$text[a + 1L] == ".") column_end <- a + 2L
  if (!is_name(a)) return(FALSE)
  if (column_end > a && !is_name(column_end)) return(FALSE)

  # Step 2: whatever follows the column part must be nothing, `alias`, or `AS alias`.
  tokens_after <- b - column_end
  if (tokens_after == 0L) return(TRUE)
  if (tokens_after == 1L) return(code$type[b] %in% c("word", "quoted"))
  if (tokens_after == 2L) {
    return(code$upper[column_end + 1L] == "AS" && code$type[b] %in% c("word", "quoted"))
  }
  FALSE
}

# SELECT a, COUNT(*) FROM t      -- `a` is neither grouped nor aggregated.
# Snowflake refuses it. Only the clear case is reported: the select list has a
# plain aggregate, there is no GROUP BY, and one item is a bare column.
rule_column_not_grouped <- function(sql, parsed) {

  code  <- parsed$code
  found <- list()

  for (block in parsed$blocks) {
    if (block$group_i > 0L) next
    select_end <- block_clause_end(block, block$select_i)
    if (!range_has_aggregate(parsed, block, block$select_i + 1L, select_end)) next

    for (item in select_items(code, block)) {
      if (!is_bare_column(code, item[1], item[2])) next
      found[[length(found) + 1L]] <- make_finding(
        id    = "column_not_grouped",
        kind  = "bug",
        title = paste0("`", code$text[item[1]], "` is not aggregated and there is no GROUP BY"),
        why   = paste("When a SELECT mixes totals (COUNT, SUM, ...) with plain columns,",
                      "every plain column has to be listed in GROUP BY. Snowflake stops",
                      "with an error."),
        fix   = "Add `GROUP BY` for this column, or wrap it in an aggregate such as MAX().",
        line  = code$line[item[1]],
        snippet = sql_snippet(sql, code, item[1], item[2]),
        changes_output = "yes"
      )
      break
    }
  }

  found
}


# Two tables in one FROM with the same alias (or the same name and no alias):
# Snowflake reports the name as ambiguous.
rule_duplicate_alias <- function(sql, parsed) {

  code  <- parsed$code
  found <- list()

  for (block in parsed$blocks) {
    seen <- character(0)
    for (ref in table_references(parsed, block)) {
      if (ref$alias == "") next
      if (ref$alias %in% seen) {
        found[[length(found) + 1L]] <- make_finding(
          id    = "duplicate_alias",
          kind  = "bug",
          title = paste0("The name `", tolower(ref$alias), "` is used for two tables"),
          why   = paste("Each table in a FROM needs its own alias. With a repeated name,",
                        "a column such as `", tolower(ref$alias), ".id` could mean either",
                        "table, and Snowflake reports an error."),
          fix   = "Give each table a different alias.",
          line  = code$line[ref$first_i],
          snippet = sql_snippet(sql, code, ref$first_i, ref$last_i),
          changes_output = "yes"
        )
      }
      seen <- c(seen, ref$alias)
    }
  }

  found
}


# ── Speed rules ─────────────────────────────────────────────────────────────

# Words that can sit inside a function call without being a column.
NON_COLUMN_WORDS <- c(
  CONSTANT_WORDS,
  "YEAR", "QUARTER", "MONTH", "WEEK", "DAY", "HOUR", "MINUTE", "SECOND",
  "MILLISECOND", "DAYOFWEEK", "DAYOFYEAR", "EPOCH",
  "FROM", "AND", "OR", "NOT", "IN", "IS", "LIKE", "ILIKE", "BETWEEN", "CASE",
  "WHEN", "THEN", "ELSE", "END", "AS", "DISTINCT", "INTERVAL", "ASC", "DESC",
  "BOTH", "LEADING", "TRAILING", "ALL"
)

# Functions that hide a column's values from Snowflake's partition pruning when
# they wrap that column in a WHERE condition.
WRAPPER_FUNCTIONS <- c(
  "DATE", "TO_DATE", "TRY_TO_DATE", "TO_CHAR", "TO_VARCHAR", "TO_TIMESTAMP",
  "TO_NUMBER", "TO_TIME", "YEAR", "MONTH", "DAY", "DATE_TRUNC", "TRUNC",
  "UPPER", "LOWER", "TRIM", "LTRIM", "RTRIM", "SUBSTR", "SUBSTRING", "LEFT",
  "RIGHT", "CAST", "TRY_CAST", "REPLACE", "LENGTH", "ROUND", "EXTRACT",
  "DATEADD", "DATEDIFF"
)

# Words whose presence means "the order of rows might matter", so an ORDER BY
# inside a subquery cannot be removed with certainty.
ORDER_SENSITIVE_WORDS <- c(
  "LIMIT", "TOP", "FETCH", "OFFSET", "ARRAY_AGG", "LISTAGG", "STRING_AGG",
  "FIRST_VALUE", "LAST_VALUE", "NTH_VALUE", "ROW_NUMBER", "SEQ1", "SEQ2",
  "SEQ4", "SEQ8"
)

# An IN (...) list this long is better as a table you join to.
LONG_IN_LIST <- 50

# Is token `j` probably a column name?  (not a function, a constant, a date part,
# a keyword, a table prefix such as the `t` in t.col, or a type name after ::)
looks_like_column <- function(code, j) {
  n <- nrow(code)
  if (!(code$type[j] %in% c("word", "quoted"))) return(FALSE)
  if (code$upper[j] %in% NON_COLUMN_WORDS) return(FALSE)
  if (j < n && code$text[j + 1L] %in% c("(", ".")) return(FALSE)
  if (j > 1L && (code$text[j - 1L] == "::" || code$upper[j - 1L] == "AS")) return(FALSE)
  TRUE
}

# The names of the WITH ... AS ( ) queries in the statement, in capitals.
cte_names <- function(code) {
  names_found <- character(0)
  n <- nrow(code)
  for (i in seq_len(max(n - 2L, 0L))) {
    if (code$upper[i] != "AS" || code$text[i + 1L] != "(") next
    if (!(code$upper[i + 2L] %in% c("SELECT", "WITH"))) next
    p <- i - 1L
    if (p >= 1L && code$text[p] == ")" && code$partner[p] > 1L) p <- code$partner[p] - 1L   # name (a, b) AS (
    if (p < 2L || !(code$type[p] %in% c("word", "quoted"))) next
    if (code$upper[p - 1L] == "WITH" || code$text[p - 1L] == "," ||
        code$upper[p - 1L] == "RECURSIVE") {
      names_found <- c(names_found, clean_alias(code$text[p]))
    }
  }
  names_found
}

# `SELECT *` reads every column. Snowflake stores each column separately, so each
# unneeded column is extra data to read. A new column added to the table later
# also changes your result. We cannot list the columns for you without knowing the
# table, so this is a suggestion, never an edit.
#
# Not reported when the star only passes through a subquery, a CTE or a table
# function (the columns were already chosen there), or inside EXISTS (...).
rule_select_star <- function(sql, parsed) {

  code  <- parsed$code
  found <- list()
  ctes  <- cte_names(code)

  for (block in parsed$blocks) {
    s <- block$select_i
    if (s >= 3L && code$text[s - 1L] == "(" && code$upper[s - 2L] == "EXISTS") next

    star_item <- 0L
    for (item in select_items(code, block)) {
      a <- item[1]
      is_star <- code$text[a] == "*" && code$type[a] == "symbol"
      if (!is_star && item[2] - a >= 2L && code$text[a + 1L] == "." && code$text[a + 2L] == "*") {
        is_star <- TRUE
      }
      if (is_star) {
        star_item <- a
        break
      }
    }
    if (star_item == 0L) next

    # Reads straight from at least one real table? (not a CTE, subquery or function)
    reads_a_table <- FALSE
    for (ref in table_references(parsed, block)) {
      if (ref$is_subquery || ref$is_function) next
      if (!ref$qualified && ref$name %in% ctes) next
      reads_a_table <- TRUE
    }
    if (!reads_a_table) next

    found[[length(found) + 1L]] <- make_finding(
      id    = "select_star",
      kind  = "speed",
      title = "`SELECT *` reads every column",
      why   = paste("Snowflake stores data one column at a time, so every column you do not",
                    "need is still read and moved. If the table gets a new column later,",
                    "your result changes too."),
      fix   = "List only the columns you need.",
      line  = code$line[star_item],
      snippet = sql_snippet(sql, code, star_item, min(star_item + 2L, nrow(code))),
      changes_output = "no"
    )
  }

  found
}


# A function around a column in WHERE (DATE(col) = ..., UPPER(col) = ..., or
# col::DATE = ...) hides the column's values. Snowflake skips whole chunks of a
# table by looking at each column's smallest and largest value; it usually cannot
# do that once the column is wrapped, so it reads everything.
# At most 3 are reported per query block, to keep a long WHERE readable.
rule_function_on_column <- function(sql, parsed) {

  code  <- parsed$code
  found <- list()

  for (block in parsed$blocks) {
    if (block$where_i == 0L) next
    reported <- 0L
    skip_until <- 0L     # LENGTH(TRIM(col)) is one problem, not two
    where_rows <- rows_between(block$where_i + 1L, block_clause_end(block, block$where_i))

    for (i in where_rows) {
      if (reported >= 3L) break
      if (i <= skip_until) next
      if (inside_nested_block(parsed, block, i)) next

      wrapped_text <- ""
      last_i <- i

      # A function call such as DATE(col): is there a column inside the brackets?
      if (code$upper[i] %in% WRAPPER_FUNCTIONS && i < nrow(code) &&
          code$text[i + 1L] == "(" && code$partner[i + 1L] > 0L) {
        close_i <- code$partner[i + 1L]
        for (j in rows_between(i + 2L, close_i - 1L)) {
          if (looks_like_column(code, j)) {
            wrapped_text <- code$upper[i]
            last_i <- close_i
            break
          }
        }
      }

      # A cast written col::TYPE
      if (wrapped_text == "" && code$text[i] == "::" && i > 1L &&
          looks_like_column(code, i - 1L)) {
        wrapped_text <- "::"
        last_i <- min(i + 1L, nrow(code))
      }

      if (wrapped_text == "") next
      reported <- reported + 1L
      skip_until <- last_i
      first_i <- if (wrapped_text == "::") i - 1L else i

      found[[length(found) + 1L]] <- make_finding(
        id    = "function_on_column",
        kind  = "speed",
        title = "A function around a column in WHERE can stop Snowflake skipping data",
        why   = paste("Snowflake skips whole chunks of a table by checking each column's",
                      "smallest and largest value. Once the column is wrapped in a function",
                      "(or cast), those values can no longer be used, so it usually reads",
                      "every chunk."),
        fix   = paste("Compare the plain column instead, e.g. `col >= '2026-01-01' AND",
                      "col < '2026-01-02'` instead of `DATE(col) = '2026-01-01'`."),
        line  = code$line[first_i],
        snippet = sql_snippet(sql, code, first_i, last_i),
        changes_output = "no"
      )
    }
  }

  found
}


# LIKE '%text' (a pattern starting with %) cannot be matched against a column's
# smallest and largest values, so no chunk of the table can be skipped.
rule_leading_wildcard <- function(sql, parsed) {

  code  <- parsed$code
  found <- list()

  for (block in parsed$blocks) {
    if (block$where_i == 0L) next
    where_rows <- rows_between(block$where_i + 1L, block_clause_end(block, block$where_i) - 1L)
    for (i in where_rows) {
      if (!(code$upper[i] %in% c("LIKE", "ILIKE"))) next
      if (code$type[i + 1L] != "string") next
      if (substr(code$text[i + 1L], 2, 2) != "%") next
      if (inside_nested_block(parsed, block, i)) next

      found[[length(found) + 1L]] <- make_finding(
        id    = "leading_wildcard",
        kind  = "speed",
        title = "A pattern that starts with % cannot skip any data",
        why   = paste("`LIKE '%text'` has to look at every value, because the start of the",
                      "value is not known. Snowflake cannot skip any chunk of the table."),
        fix   = paste("If you know how the value starts, use `LIKE 'text%'`. If you really need",
                      "\"contains\", combine it with another filter that does skip data."),
        line  = code$line[i],
        snippet = sql_snippet(sql, code, max(i - 1L, 1L), i + 1L),
        changes_output = "no"
      )
    }
  }

  found
}


# `x IN (1, 2, 3, ... 200 values ...)`: a very long list is slow to compile and
# hard to maintain. Put the values in a small table or a VALUES CTE and join.
rule_long_in_list <- function(sql, parsed) {

  code  <- parsed$code
  n     <- nrow(code)
  found <- list()

  for (i in seq_len(max(n - 1L, 0L))) {
    if (code$upper[i] != "IN" || code$text[i + 1L] != "(") next
    close_i <- code$partner[i + 1L]
    if (close_i == 0L) next
    list_depth <- code$depth[i + 1L] + 1L

    commas <- 0L
    has_select <- FALSE
    for (j in rows_between(i + 2L, close_i - 1L)) {
      if (code$depth[j] == list_depth && code$text[j] == ",") commas <- commas + 1L
      if (code$upper[j] == "SELECT") has_select <- TRUE
    }
    if (has_select || commas + 1L < LONG_IN_LIST) next

    found[[length(found) + 1L]] <- make_finding(
      id    = "long_in_list",
      kind  = "speed",
      title = paste0("An IN list with ", commas + 1L, " values"),
      why   = paste("Very long lists are slow to compile, easy to get wrong, and have to be",
                    "edited in the SQL every time they change."),
      fix   = paste("Put the values in a small table (or a CTE built with VALUES) and JOIN to",
                    "it, or use `IN (SELECT ...)`."),
      line  = code$line[i],
      snippet = sql_snippet(sql, code, i, min(i + 6L, close_i)),
      changes_output = "no"
    )
  }

  found
}


# ORDER BY inside a subquery or CTE without LIMIT does nothing useful: the outer
# query is free to reorder, and the sort costs time. The edit removes it, but only
# when nothing could depend on the order:
#   - the statement is a plain query (or a function body), not INSERT/CREATE ... AS,
#   - there is no LIMIT / TOP / FETCH / OFFSET anywhere in it, and
#   - none of ORDER_SENSITIVE_WORDS (ARRAY_AGG, LISTAGG, ROW_NUMBER ...) appears.
# If we cannot be sure, the finding is shown and the SQL is left alone.
rule_order_by_in_subquery <- function(sql, parsed) {

  code  <- parsed$code
  found <- list()

  first_word <- code$upper[1]
  is_plain_query <- first_word %in% c("SELECT", "WITH") || parsed$body_quote != ""
  if (!is_plain_query) return(found)

  order_matters_somewhere <- any(code$upper %in% ORDER_SENSITIVE_WORDS)

  for (block in parsed$blocks) {
    if (block$depth == 0L || block$order_i == 0L) next
    if (block$limit_i > 0L || block$has_top) next

    # Cut the clause out together with the white space in front of it.
    start <- code$start[block$order_i]
    while (start > 1L && grepl("[[:space:]]", substr(sql, start - 1L, start - 1L))) {
      start <- start - 1L
    }
    edit <- NULL
    if (!order_matters_somewhere) {
      edit <- list(start = start, end = code$end[block$end_i], text = "", level = "safe")
    }

    found[[length(found) + 1L]] <- make_finding(
      id    = "order_by_in_subquery",
      kind  = "speed",
      title = "ORDER BY inside a subquery or CTE is wasted work",
      why   = paste("Rows coming out of a subquery have no promised order, so the outer query",
                    "may shuffle them anyway. The sort adds nothing and may cost time."),
      fix   = if (is.null(edit)) {
                paste("Remove it if nothing relies on the order. It was kept here because",
                      "the query uses LIMIT, ROW_NUMBER, ARRAY_AGG or similar.")
              } else {
                "Remove the ORDER BY here and sort once, in the outermost query, if you need it."
              },
      line  = code$line[block$order_i],
      snippet = sql_snippet(sql, code, block$order_i, min(block$order_i + 3L, block$end_i)),
      changes_output = "no",
      edit  = edit
    )
  }

  found
}


# UNION removes duplicate rows, which means sorting or hashing the whole result.
# UNION ALL just stacks the parts. They give different results only when the
# parts can produce identical rows, which we cannot know, so the edit is
# "may change output".
rule_union_vs_union_all <- function(sql, parsed) {

  code  <- parsed$code
  n     <- nrow(code)
  found <- list()

  for (i in seq_len(n)) {
    if (code$upper[i] != "UNION") next
    if (i < n && code$upper[i + 1L] %in% c("ALL", "DISTINCT")) next

    found[[length(found) + 1L]] <- make_finding(
      id    = "union_vs_union_all",
      kind  = "speed",
      title = "UNION removes duplicates, UNION ALL does not (and is cheaper)",
      why   = paste("UNION has to compare every row with every other to drop duplicates.",
                    "If the parts can never return the same row, or duplicates are fine,",
                    "UNION ALL gives the same rows without that work."),
      fix   = "Use `UNION ALL` if duplicates are impossible or acceptable.",
      line  = code$line[i],
      snippet = sql_snippet(sql, code, i, i),
      changes_output = "maybe",
      edit  = list(start = code$start[i], end = code$end[i], text = "UNION ALL",
                   level = "changes_output")
    )
  }

  found
}


# SELECT DISTINCT over a join is very often there to hide rows that the join
# multiplied. DISTINCT then sorts or hashes the whole result to undo the damage.
rule_distinct_with_join <- function(sql, parsed) {

  code  <- parsed$code
  found <- list()

  for (block in parsed$blocks) {
    after_select <- block$select_i + 1L
    if (after_select > block$end_i || code$upper[after_select] != "DISTINCT") next
    if (length(table_references(parsed, block)) < 2L) next

    found[[length(found) + 1L]] <- make_finding(
      id    = "distinct_with_join",
      kind  = "speed",
      title = "SELECT DISTINCT over a join often hides duplicated rows",
      why   = paste("If a join pairs one row with several matches, the result repeats it,",
                    "and DISTINCT is then used to squash the repeats. Sorting everything",
                    "to remove them is expensive, and it can hide a join that is wrong."),
      fix   = paste("Check why rows repeat. Often one side should be reduced first",
                    "(GROUP BY, or a subquery with one row per key) before joining."),
      line  = code$line[after_select],
      snippet = sql_snippet(sql, code, block$select_i, min(after_select + 2L, block$end_i)),
      changes_output = "maybe"
    )
  }

  found
}


# COUNT(DISTINCT x) is exact but costly on big tables. APPROX_COUNT_DISTINCT(x)
# is much cheaper and usually within about 2%. The result is NOT identical, so
# this finding only appears for the goal that allows the output to change.
rule_count_distinct <- function(sql, parsed) {

  code  <- parsed$code
  n     <- nrow(code)
  found <- list()
  if (parsed$goal != "may_change") return(found)

  for (i in seq_len(max(n - 3L, 0L))) {
    if (code$upper[i] != "COUNT" || code$text[i + 1L] != "(" || code$upper[i + 2L] != "DISTINCT") next
    close_i <- code$partner[i + 1L]
    if (close_i == 0L) next

    # APPROX_COUNT_DISTINCT is used here with one argument only.
    has_comma <- FALSE
    for (j in rows_between(i + 3L, close_i - 1L)) {
      if (code$depth[j] == code$depth[i + 1L] + 1L && code$text[j] == ",") has_comma <- TRUE
    }
    if (has_comma) next

    found[[length(found) + 1L]] <- make_finding(
      id    = "count_distinct",
      kind  = "speed",
      title = "COUNT(DISTINCT ...) can be replaced by a much cheaper estimate",
      why   = paste("Counting exact distinct values means remembering every value.",
                    "APPROX_COUNT_DISTINCT uses a small summary instead and is typically",
                    "within about 2% of the exact number."),
      fix   = "Use `APPROX_COUNT_DISTINCT(x)` if an estimate is good enough.",
      line  = code$line[i],
      snippet = sql_snippet(sql, code, i, close_i),
      changes_output = "yes",
      # The edit covers "COUNT(DISTINCT " including the space after DISTINCT.
      edit  = list(start = code$start[i], end = code$start[i + 3L] - 1L,
                   text = "APPROX_COUNT_DISTINCT(", level = "changes_output")
    )
  }

  found
}


# The same subquery written twice (same text, ignoring spacing and comments).
# Write it once in a WITH clause so the logic lives in one place and Snowflake
# can see it is the same thing. Only subqueries of 60+ characters are compared.
rule_repeated_subquery <- function(sql, parsed) {

  code  <- parsed$code
  found <- list()

  seen_text <- character(0)
  skip_from <- integer(0)    # blocks already inside a reported repeat
  skip_to   <- integer(0)

  for (block in parsed$blocks) {
    if (block$depth == 0L) next
    inside_reported <- FALSE
    for (r in seq_along(skip_from)) {
      if (block$select_i >= skip_from[r] && block$select_i <= skip_to[r]) inside_reported <- TRUE
    }
    if (inside_reported) next

    pieces <- ifelse(code$type[block$select_i:block$end_i] == "word",
                     code$upper[block$select_i:block$end_i],
                     code$text[block$select_i:block$end_i])
    key <- paste(pieces, collapse = " ")
    if (nchar(key) < 60) next

    if (key %in% seen_text) {
      found[[length(found) + 1L]] <- make_finding(
        id    = "repeated_subquery",
        kind  = "speed",
        title = "The same subquery is written more than once",
        why   = paste("Writing the same logic twice means two places to fix, and Snowflake",
                      "may compute it twice."),
        fix   = "Define it once in a `WITH name AS (...)` and select from `name` in both places.",
        line  = code$line[block$select_i],
        snippet = sql_snippet(sql, code, block$select_i, block$end_i),
        changes_output = "no"
      )
      skip_from <- c(skip_from, block$select_i)
      skip_to   <- c(skip_to, block$end_i)
    } else {
      seen_text <- c(seen_text, key)
    }
  }

  found
}


# No WHERE, QUALIFY, HAVING, LIMIT or TOP anywhere, no grouping and no
# aggregate, but at least one real table: every row of the table comes back.
# That is sometimes exactly what is wanted, so the wording says so.
rule_no_filter <- function(sql, parsed) {

  code  <- parsed$code
  found <- list()
  ctes  <- cte_names(code)

  first_table_line <- 0L
  for (block in parsed$blocks) {
    if (block$where_i > 0L || block$qualify_i > 0L || block$having_i > 0L ||
        block$group_i > 0L || block$limit_i > 0L || block$has_top) return(found)
    if (range_has_aggregate(parsed, block, block$select_i, block$end_i)) return(found)

    for (ref in table_references(parsed, block)) {
      if (ref$is_subquery || ref$is_function) next
      if (!ref$qualified && ref$name %in% ctes) next
      if (first_table_line == 0L) first_table_line <- code$line[ref$first_i]
    }
  }
  if (first_table_line == 0L) return(found)

  list(make_finding(
    id    = "no_filter",
    kind  = "speed",
    title = "No filter: every row of the table is read and returned",
    why   = paste("With no WHERE, QUALIFY or LIMIT, Snowflake reads the whole table and",
                  "sends all of it back. That is fine if you need it all; on a big table it is",
                  "the most expensive way to run the query."),
    fix   = paste("Add a WHERE (for example a date range or a study id), or LIMIT for a",
                  "quick look."),
    line  = first_table_line,
    snippet = sql_snippet(sql, code, parsed$blocks[[1]]$select_i,
                          min(parsed$blocks[[1]]$select_i + 8L, nrow(code))),
    changes_output = "no"
  ))
}


# ── The "shrink the result" goal ────────────────────────────────────────────
# The user fills in up to three things and we turn them into edits:
#   columns       "id, name, status"  replaces a bare SELECT * (nothing else)
#   max_rows      100                 adds LIMIT 100 if the query has no limit
#   date_column + days   created, 30  adds  created >= DATEADD(day, -30, CURRENT_DATE)
# Only the OUTERMOST SELECT is touched, and only a query with exactly one of them
# (a UNION has several, so it is left for the user). Every edit is level "shrink":
# the output changes on purpose.

# The text of a shrink setting: "" when it is missing, otherwise trimmed.
shrink_text <- function(value) {
  if (is.null(value) || length(value) == 0 || is.na(value[1])) return("")
  trimws(as.character(value[1]))
}

# A name such as  created  or  t.created  (letters, digits, _ and $ only).
is_plain_column_name <- function(text) {
  grepl("^[A-Za-z_][A-Za-z0-9_$]*(\\.[A-Za-z_][A-Za-z0-9_$]*)*$", text)
}

# A whole number above zero, written with digits only.
is_positive_whole_number <- function(text) {
  grepl("^[0-9]+$", text) && as.numeric(text) > 0
}

# An edit that only adds text: it goes right after character `position`.
insert_after <- function(position, text) {
  list(start = position + 1L, end = position, text = text, level = "shrink")
}

# A finding of kind "tidy" that explains why a shrink setting was not used.
shrink_note <- function(id, title, why, fix, line = 1L) {
  make_finding(id = id, kind = "tidy", title = title, why = why, fix = fix,
               line = line, snippet = "", changes_output = "no")
}

build_shrink_findings <- function(sql, parsed, shrink) {

  code  <- parsed$code
  found <- list()

  columns_text <- shrink_text(shrink$columns)
  rows_text    <- shrink_text(shrink$max_rows)
  date_column  <- shrink_text(shrink$date_column)
  days_text    <- shrink_text(shrink$days)

  asked_columns <- nzchar(columns_text)
  asked_rows    <- nzchar(rows_text)
  asked_date    <- nzchar(date_column) || nzchar(days_text)

  if (!asked_columns && !asked_rows && !asked_date) {
    return(list(shrink_note(
      "shrink_nothing_asked", "Nothing to shrink yet",
      "This goal needs to know how to make the result smaller.",
      "Fill in at least one of: the columns you need, a maximum number of rows, or a date column with a number of days.")))
  }

  top_level <- list()
  for (block in parsed$blocks) {
    if (block$depth == 0L) top_level[[length(top_level) + 1L]] <- block
  }
  if (length(top_level) != 1L) {
    return(list(shrink_note(
      "shrink_not_single", "These settings cannot be applied automatically",
      "The query has more than one top-level SELECT (for example a UNION), so it is not clear where to apply them.",
      "Apply the columns, row limit or date filter to each part yourself.")))
  }
  block <- top_level[[1]]

  # 1. Columns: replace a bare SELECT * with the list.
  if (asked_columns) {
    parts <- trimws(strsplit(columns_text, ",", fixed = TRUE)[[1]])
    parts <- parts[nzchar(parts)]
    bad   <- parts[!is_plain_column_name(parts)]

    star_i <- 0L
    for (item in select_items(code, block)) {
      if (item[1] == item[2] && code$text[item[1]] == "*") star_i <- item[1]
    }

    if (length(parts) == 0L || length(bad) > 0L) {
      found[[length(found) + 1L]] <- shrink_note(
        "shrink_bad_columns", "The column list was not used",
        paste0("Column names may only contain letters, digits, _ and $ (with an optional table prefix). Problem with: ",
               paste(bad, collapse = ", ")),
        "Enter the names separated by commas, e.g. `id, name, status`.")
    } else if (star_i == 0L) {
      found[[length(found) + 1L]] <- shrink_note(
        "shrink_columns_not_star", "The SELECT already lists its columns",
        "A column list can only replace a bare `SELECT *`.",
        "Delete the columns you do not need from the SELECT list.",
        line = code$line[block$select_i])
    } else {
      found[[length(found) + 1L]] <- make_finding(
        id = "shrink_columns", kind = "speed",
        title = paste0("Return only ", length(parts), " column(s) instead of all of them"),
        why = "Fewer columns means less data read, moved and stored.",
        fix = "The `*` was replaced with your list.",
        line = code$line[star_i], snippet = sql_snippet(sql, code, star_i, star_i),
        changes_output = "yes",
        edit = list(start = code$start[star_i], end = code$end[star_i],
                    text = paste(parts, collapse = ", "), level = "shrink"))
    }
  }

  # 2. Rows: add LIMIT n.
  if (asked_rows) {
    last_i <- block$end_i
    if (!is_positive_whole_number(rows_text)) {
      found[[length(found) + 1L]] <- shrink_note(
        "shrink_bad_rows", "The row limit was not used",
        "The maximum rows must be a whole number above zero.",
        "Enter a number such as 100.")
    } else if (block$limit_i > 0L || block$has_top) {
      found[[length(found) + 1L]] <- shrink_note(
        "shrink_has_limit", "The query already limits its rows",
        "A LIMIT or TOP is already there, so no second one was added.",
        "Change the existing number if you want fewer rows.",
        line = code$line[max(block$limit_i, block$select_i)])
    } else {
      found[[length(found) + 1L]] <- make_finding(
        id = "shrink_rows", kind = "speed",
        title = paste0("Return at most ", rows_text, " rows"),
        why = paste("Stops the query after enough rows.",
                    if (block$order_i == 0L)
                      "There is no ORDER BY, so which rows you get is not defined."
                    else ""),
        fix = paste0("`LIMIT ", rows_text, "` was added at the end."),
        line = code$line[last_i], snippet = sql_snippet(sql, code, last_i, last_i),
        changes_output = "yes",
        edit = insert_after(code$end[last_i], paste0(" LIMIT ", rows_text)))
    }
  }

  # 3. Date filter.
  if (asked_date) {
    if (!is_plain_column_name(date_column) || !is_positive_whole_number(days_text)) {
      found[[length(found) + 1L]] <- shrink_note(
        "shrink_bad_date", "The date filter was not used",
        "It needs both a column name (letters, digits, _ and $) and a whole number of days.",
        "Enter for example `created` and `30`.")
    } else if (block$from_i == 0L) {
      found[[length(found) + 1L]] <- shrink_note(
        "shrink_no_from", "The date filter was not used",
        "There is no FROM clause to filter.", "Add the filter by hand.")
    } else {
      condition <- paste0(date_column, " >= DATEADD(day, -", days_text, ", CURRENT_DATE)")

      if (block$where_i > 0L) {
        where_end  <- block_clause_end(block, block$where_i)
        where_rows <- rows_between(block$where_i + 1L, where_end)
        has_or <- FALSE
        for (k in where_rows) {
          if (code$depth[k] == block$depth && code$upper[k] == "OR") has_or <- TRUE
        }
        if (has_or) {
          # An OR would swallow our AND, so put the existing conditions in brackets.
          old_where <- substr(sql, code$start[block$where_i + 1L], code$end[where_end])
          edit <- list(start = code$start[block$where_i + 1L], end = code$end[where_end],
                       text = paste0("(", old_where, ") AND ", condition), level = "shrink")
        } else {
          edit <- insert_after(code$end[where_end], paste0(" AND ", condition))
        }
      } else {
        later <- c(block$group_i, block$having_i, block$qualify_i, block$order_i, block$limit_i)
        later <- later[later > 0L]
        last_before <- block$end_i
        if (length(later) > 0L) last_before <- min(later) - 1L
        edit <- insert_after(code$end[last_before], paste0(" WHERE ", condition))
      }

      found[[length(found) + 1L]] <- make_finding(
        id = "shrink_date", kind = "speed",
        title = paste0("Only the last ", days_text, " days of ", date_column),
        why = "A date filter lets Snowflake skip the older chunks of the table.",
        fix = paste0("`", condition, "` was added to the WHERE."),
        line = code$line[max(block$where_i, block$from_i)],
        snippet = condition,
        changes_output = "yes", edit = edit)
    }
  }

  found
}


# ── Showing what changed ────────────────────────────────────────────────────

# Compares two lists of lines and returns one row per step, in order:
#   tag "eq" (same on both sides), "del" (only in a) or "ins" (only in b)
#   ai  line number in a (NA for "ins");  bi  line number in b (NA for "del")
#
# Most edits touch a few lines, so the unchanged lines at the start and end are
# set aside first and only the middle is compared. The middle uses the classic
# longest-common-subsequence table (the same idea as scripts/build_query_diff.R,
# which is not shipped with the app, so it is repeated here). If the middle is
# very large, it is shown as "all removed, then all added" instead.
line_diff_ops <- function(a, b) {

  n <- length(a)
  m <- length(b)

  prefix <- 0L
  while (prefix < n && prefix < m && a[prefix + 1L] == b[prefix + 1L]) {
    prefix <- prefix + 1L
  }
  suffix <- 0L
  while (suffix < n - prefix && suffix < m - prefix && a[n - suffix] == b[m - suffix]) {
    suffix <- suffix + 1L
  }

  mid_a <- rows_between(prefix + 1L, n - suffix)     # positions in a
  mid_b <- rows_between(prefix + 1L, m - suffix)     # positions in b
  na <- length(mid_a)
  nb <- length(mid_b)

  mid_tag <- character(0)
  mid_ai  <- integer(0)
  mid_bi  <- integer(0)

  if (na * nb > 2000000) {
    mid_tag <- c(rep("del", na), rep("ins", nb))
    mid_ai  <- c(mid_a, rep(NA_integer_, nb))
    mid_bi  <- c(rep(NA_integer_, na), mid_b)
  } else if (na > 0 || nb > 0) {
    x <- a[mid_a]
    y <- b[mid_b]

    # table[i, j] = how many lines x[i..] and y[j..] have in common, in order.
    table <- matrix(0L, nrow = na + 1L, ncol = nb + 1L)
    for (i in rev(seq_len(na))) {
      for (j in rev(seq_len(nb))) {
        if (x[i] == y[j]) {
          table[i, j] <- table[i + 1L, j + 1L] + 1L
        } else if (table[i + 1L, j] >= table[i, j + 1L]) {
          table[i, j] <- table[i + 1L, j]
        } else {
          table[i, j] <- table[i, j + 1L]
        }
      }
    }

    # Walk from the top: keep a match, otherwise drop or add whichever line
    # keeps the most in common.
    i <- 1L
    j <- 1L
    while (i <= na || j <= nb) {
      if (i <= na && j <= nb && x[i] == y[j]) {
        mid_tag <- c(mid_tag, "eq");  mid_ai <- c(mid_ai, mid_a[i]);  mid_bi <- c(mid_bi, mid_b[j])
        i <- i + 1L
        j <- j + 1L
      } else if (j > nb || (i <= na && table[i + 1L, j] >= table[i, j + 1L])) {
        mid_tag <- c(mid_tag, "del"); mid_ai <- c(mid_ai, mid_a[i]);  mid_bi <- c(mid_bi, NA_integer_)
        i <- i + 1L
      } else {
        mid_tag <- c(mid_tag, "ins"); mid_ai <- c(mid_ai, NA_integer_); mid_bi <- c(mid_bi, mid_b[j])
        j <- j + 1L
      }
    }
  }

  data.frame(
    tag = c(rep("eq", prefix), mid_tag, rep("eq", suffix)),
    ai  = c(seq_len(prefix), mid_ai, rows_between(n - suffix + 1L, n)),
    bi  = c(seq_len(prefix), mid_bi, rows_between(m - suffix + 1L, m)),
    stringsAsFactors = FALSE
  )
}


# What the page shows for "show changes": the changed lines with a little
# context around each, and a "gap" row standing in for long unchanged stretches.
# Returns a data frame: tag ("same", "removed", "added" or "gap"), text,
# old_line, new_line. Nothing changed gives zero rows.
sql_diff_rows <- function(original, revised, context = 2L) {

  a <- strsplit(original, "\n", fixed = TRUE)[[1]]
  b <- strsplit(revised,  "\n", fixed = TRUE)[[1]]
  ops <- line_diff_ops(a, b)

  empty <- data.frame(tag = character(0), text = character(0),
                      old_line = integer(0), new_line = integer(0),
                      stringsAsFactors = FALSE)
  if (nrow(ops) == 0L || all(ops$tag == "eq")) return(empty)

  # Keep every changed step and `context` steps either side of it.
  keep <- ops$tag != "eq"
  for (k in which(ops$tag != "eq")) {
    keep[max(1L, k - context):min(nrow(ops), k + context)] <- TRUE
  }

  tags <- character(0); texts <- character(0)
  olds <- integer(0);   news  <- integer(0)
  skipped <- 0L

  for (k in seq_len(nrow(ops))) {
    if (!keep[k]) {
      skipped <- skipped + 1L
      next
    }
    if (skipped > 0L) {
      tags  <- c(tags, "gap")
      texts <- c(texts, paste(skipped, "unchanged line(s)"))
      olds  <- c(olds, NA_integer_);  news <- c(news, NA_integer_)
      skipped <- 0L
    }
    if (ops$tag[k] == "eq") {
      tags <- c(tags, "same");    texts <- c(texts, a[ops$ai[k]])
    } else if (ops$tag[k] == "del") {
      tags <- c(tags, "removed"); texts <- c(texts, a[ops$ai[k]])
    } else {
      tags <- c(tags, "added");   texts <- c(texts, b[ops$bi[k]])
    }
    olds <- c(olds, ops$ai[k]);  news <- c(news, ops$bi[k])
  }
  if (skipped > 0L) {
    tags  <- c(tags, "gap")
    texts <- c(texts, paste(skipped, "unchanged line(s)"))
    olds  <- c(olds, NA_integer_);  news <- c(news, NA_integer_)
  }

  data.frame(tag = tags, text = texts, old_line = olds, new_line = news,
             stringsAsFactors = FALSE)
}


# SQL the user can run in Snowflake to check that the revised query returns the
# same rows as the original. We do not run anything ourselves, so this is how
# "same output" gets proven. Returns NULL when the two are the same text.
#   $row_counts    one row per version: are the counts equal?
#   $differences   rows that appear in one version but not in the other
#                  (empty result = same rows; NULLs compare as equal here)
# A newline goes before every closing bracket so a trailing `-- comment` in the
# query cannot swallow it.
build_compare_sql <- function(original, revised) {

  original <- trimws(original)
  revised  <- trimws(revised)
  if (identical(original, revised)) return(NULL)

  row_counts <- paste0(
    "SELECT 'original' AS version, COUNT(*) AS row_count FROM (\n", original, "\n)\n",
    "UNION ALL\n",
    "SELECT 'revised', COUNT(*) FROM (\n", revised, "\n);")

  differences <- paste0(
    "SELECT 'only in original' AS found_in, * FROM (\n",
    "  SELECT * FROM (\n", original, "\n  )\n",
    "  EXCEPT\n",
    "  SELECT * FROM (\n", revised, "\n  )\n",
    ")\n",
    "UNION ALL\n",
    "SELECT 'only in revised', * FROM (\n",
    "  SELECT * FROM (\n", revised, "\n  )\n",
    "  EXCEPT\n",
    "  SELECT * FROM (\n", original, "\n  )\n",
    ");")

  list(row_counts = row_counts, differences = differences)
}


# ── 4. Putting it together ──────────────────────────────────────────────────

# Which edit levels does each goal allow?
levels_allowed_for_goal <- function(goal) {
  if (goal == "identical")  return(c("safe"))
  if (goal == "may_change") return(c("safe", "changes_output"))
  if (goal == "shrink")     return(c("safe", "shrink"))
  character(0)   # "check_only" and anything unknown: change nothing
}


# Makes the edits and returns the new text. Each edit replaces the characters
# start..end. Edits are applied from the END of the text backwards, so an edit
# near the end cannot shift the positions of an edit nearer the start. An edit
# that overlaps one already made is skipped rather than risk garbled SQL.
# Returns list(sql, made) where `made` says which edits were applied.
apply_edits <- function(sql, edits) {

  made <- rep(FALSE, length(edits))
  if (length(edits) == 0) return(list(sql = sql, made = made))

  starts <- vapply(edits, function(e) e$start, numeric(1))
  order_to_apply <- order(starts, decreasing = TRUE)

  lowest_start_used <- nchar(sql) + 2L
  for (index in order_to_apply) {
    edit <- edits[[index]]
    if (edit$end >= lowest_start_used) next   # overlaps an edit already made
    before <- substr(sql, 1, edit$start - 1L)
    after  <- substr(sql, edit$end + 1L, nchar(sql))
    sql    <- paste0(before, edit$text, after)
    lowest_start_used <- edit$start
    made[index] <- TRUE
  }

  list(sql = sql, made = made)
}


# Runs everything and returns the result the page shows.
#   goal        "identical", "may_change", "shrink" or "check_only"
#   check_bugs  FALSE hides the findings of kind "bug"
#   shrink      list(columns, max_rows, date_column, days); used by goal "shrink"
analyze_sql <- function(sql, goal = "identical", check_bugs = TRUE, shrink = NULL) {

  if (is.null(sql) || length(sql) == 0 || is.na(sql[1])) sql <- ""
  sql <- sql[1]

  # Browsers and Windows files end lines with \r\n; positions are simpler with \n.
  sql <- gsub("\r\n", "\n", sql, fixed = TRUE)
  sql <- gsub("\r",   "\n", sql, fixed = TRUE)

  result <- list(
    is_empty = FALSE, goal = goal, original_sql = sql, revised_sql = sql,
    statement_sql = "", findings = list(), n_applied = 0L,
    extra_statements = FALSE, parse_ok = TRUE, body_quote = "", block_count = 0L
  )

  if (!nzchar(trimws(sql))) {
    result$is_empty <- TRUE
    return(result)
  }

  parsed <- sql_parse(sql)
  result$parse_ok          <- parsed$ok
  result$extra_statements  <- parsed$extra_statements
  result$statement_sql     <- parsed$statement_sql
  result$body_quote        <- parsed$body_quote
  result$block_count       <- length(parsed$blocks)

  if (nrow(parsed$code) == 0) {
    result$is_empty <- TRUE
    return(result)
  }

  findings <- list()

  # Broken quotes or brackets: report only those. Every other rule would be
  # guessing where a block starts and ends.
  if (!parsed$ok) {
    for (p in seq_len(nrow(parsed$problems))) {
      findings[[length(findings) + 1L]] <- make_finding(
        id = parsed$problems$id[p], kind = "bug",
        title = "The SQL is not well formed",
        why = parsed$problems$message[p],
        fix = "Fix this first; the other checks need a well-formed query.",
        line = parsed$problems$line[p],
        snippet = substr(sql, parsed$problems$pos[p],
                         min(parsed$problems$pos[p] + 60L, nchar(sql))),
        changes_output = "yes"
      )
    }
  } else {
    # Some rules only apply to some goals, so they get to see the goal.
    parsed$goal <- goal

    rules <- list(
      rule_equals_null,
      rule_not_in_subquery,
      rule_left_join_filtered,
      rule_cartesian_join,
      rule_limit_without_order,
      rule_aggregate_in_where,
      rule_column_not_grouped,
      rule_duplicate_alias,
      rule_select_star,
      rule_function_on_column,
      rule_leading_wildcard,
      rule_long_in_list,
      rule_order_by_in_subquery,
      rule_union_vs_union_all,
      rule_distinct_with_join,
      rule_count_distinct,
      rule_repeated_subquery,
      rule_no_filter
    )
    for (rule in rules) {
      for (finding in rule(sql, parsed)) {
        findings[[length(findings) + 1L]] <- finding
      }
    }

    # The shrink settings turn into findings (each with an edit) as well.
    if (goal == "shrink") {
      for (finding in build_shrink_findings(sql, parsed, shrink)) {
        findings[[length(findings) + 1L]] <- finding
      }
    }
  }

  # "Check for errors and bugs" off: hide the bug findings.
  if (!check_bugs) {
    keep <- vapply(findings, function(f) f$kind != "bug", logical(1))
    findings <- findings[keep]
  }

  # Order: bugs first, then speed, then tidy; inside a kind, by line.
  if (length(findings) > 1) {
    kind_rank <- c(bug = 1, speed = 2, tidy = 3)
    ranks <- vapply(findings, function(f) kind_rank[[f$kind]], numeric(1))
    lines <- vapply(findings, function(f) as.numeric(f$line), numeric(1))
    findings <- findings[order(ranks, lines)]
  }

  # Make the edits this goal allows.
  allowed   <- levels_allowed_for_goal(goal)
  edits     <- list()
  edit_owner <- integer(0)
  for (f in seq_along(findings)) {
    edit <- findings[[f]]$edit
    if (!is.null(edit) && edit$level %in% allowed) {
      # Inside a '...'-wrapped function body every quote must be doubled.
      if (parsed$body_quote == "'") edit$text <- gsub("'", "''", edit$text, fixed = TRUE)
      edits[[length(edits) + 1L]] <- edit
      edit_owner <- c(edit_owner, f)
    }
  }
  edited <- apply_edits(sql, edits)
  for (e in seq_along(edits)) {
    findings[[edit_owner[e]]]$applied <- edited$made[e]
  }

  result$findings    <- findings
  result$revised_sql <- edited$sql
  result$n_applied   <- sum(edited$made)

  # SQL to run in Snowflake to compare the two versions (result$compare_sql;
  # it stays absent, so reads as NULL, when there is nothing to compare). Only
  # for a plain query that kept its columns: a function definition cannot be
  # wrapped in a SELECT, and the shrink goal changes the output on purpose.
  is_query <- parsed$code$upper[1] %in% c("SELECT", "WITH") && parsed$body_quote == ""
  if (result$n_applied > 0 && is_query && goal != "shrink") {
    text_after_statement <- nchar(sql) - parsed$statement_end
    revised_statement <- substr(edited$sql, parsed$statement_start,
                                nchar(edited$sql) - text_after_statement)
    result$compare_sql <- build_compare_sql(parsed$statement_sql, revised_statement)
  }

  result
}
