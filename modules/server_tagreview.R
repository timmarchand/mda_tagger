# =============================================================================
# modules/server_tagreview.R
# Tag Review Server Module (fixtagging)
# =============================================================================
#
# How this module sees the tagged text
# ------------------------------------
# processingServer() stores each document's tagged_text with feature tags as
# separate whitespace-delimited tokens after the word they belong to:
#
#   "I_PRP <FPP1> think_VBP <PRIV> <VPRT> that_IN <THVC> the_DT ..."
#
# Tag review works on one row per WORD, merging the feature tags back onto it
# (the same merge the KWIC module does), so a row's tag is the full tag string:
#
#   word = "think", tag = "VBP<PRIV><VPRT>"
#
# Corrections replace that full tag string. Changing the POS part does not
# re-run the feature tagger, so any feature tags that should change must be
# edited too (e.g. "NN<NN>" -> "VB<VPRT>").
#
# Corrections are an ordered log replayed on top of the untouched processing
# output. Nothing reaches Results / KWIC / Export until the user clicks
# "Apply corrections to results", which rebuilds tagged_text for the changed
# documents and rescores the whole corpus with the settings of the run.

# ---- Tag format -------------------------------------------------------------

# A POS tag (no spaces, underscores or angle brackets) followed by zero or
# more feature tags: "VB", "VBP<PRIV><VPRT>", "PRP$", "."
TAG_FORMAT_REGEX <- "^[^\\s_<>]+(<[^\\s<>]+>)*$"

is_valid_tag <- function(x) {
  !is.na(x) & str_detect(x, TAG_FORMAT_REGEX)
}

# ---- Empty correction log ---------------------------------------------------
# One row per TARGET token. Every row created by one user action (one click
# of "Correct Selected", one slot correction, one bulk rule) shares a
# correction_id, so the log table, undo and the replay status all work per
# action rather than per token. Bulk rules are a single row with no
# doc_id / position: they apply to every token whose word and tag match at
# that point in the replay.
empty_correction_log <- function() {
  tibble(
    correction_id = integer(),
    scope         = character(),   # "single", "slot" or "bulk"
    doc_id        = character(),
    position      = integer(),     # word position within the document
    word          = character(),
    old_tag       = character(),
    new_tag       = character(),
    ignore_case   = logical(),     # bulk only: word matched ignoring case
    note          = character(),   # e.g. 'slot 3 of "in order to"'
    context       = character(),   # a few words either side, target in [ ]
    timestamp     = as.POSIXct(character())
  )
}

LOG_REQUIRED_COLS <- c("correction_id", "scope", "doc_id", "position",
                       "word", "old_tag", "new_tag")

# ---- Parsing -----------------------------------------------------------------

#' Parse one document's tagged_text into one row per word
#'
#' Feature tokens ("<NN>") attach to the word token before them. The POS tag
#' is everything after the word token's LAST underscore, as in
#' add_awl_ttr(). A token that can't be split that way (no underscore, or a
#' feature tag with no word before it) is kept verbatim in `raw` with tag NA,
#' so it is shown but can't be corrected, and is rebuilt unchanged.
#'
#' @return tibble(doc_id, position, word, tag, raw)
parse_tagged_units <- function(tagged_text, doc_id) {
  empty <- tibble(doc_id = character(), position = integer(), word = character(),
                  tag = character(), raw = character())
  if (length(tagged_text) == 0 || is.na(tagged_text) || !nzchar(trimws(tagged_text))) {
    return(empty)
  }

  toks <- str_split(str_trim(tagged_text), "\\s+")[[1]]
  is_feat <- str_detect(toks, "^<[^<>]+>$")
  unit <- cumsum(!is_feat)
  # Feature tokens before the first word token become units of their own
  if (any(unit == 0)) {
    is_feat[unit == 0] <- FALSE
    unit <- cumsum(!is_feat)
  }

  heads <- toks[!is_feat]
  feats <- vapply(
    split(toks[is_feat], factor(unit[is_feat], levels = seq_along(heads))),
    paste, character(1), collapse = ""
  )

  splittable <- str_detect(heads, "._[^_]+$")
  word <- ifelse(splittable, str_replace(heads, "_[^_]+$", ""), heads)
  pos  <- ifelse(splittable, str_extract(heads, "[^_]+$"), NA_character_)
  tag  <- ifelse(splittable, paste0(pos, feats), NA_character_)

  # A pre-tagged upload in merged form ("study_NN<NN>") puts the features in
  # the head itself; that still parses to word "study", tag "NN<NN>".
  raw <- ifelse(splittable, NA_character_,
                ifelse(nzchar(feats), paste(heads, str_replace_all(feats, "><", "> <")), heads))

  tibble(doc_id = doc_id, position = seq_along(heads), word = word, tag = tag, raw = raw)
}

#' Rebuild the per-word token strings for one document, in the same shape
#' processingServer() stores in tagged_texts: "think_VBP <PRIV> <VPRT>"
rebuild_units <- function(word, tag, raw) {
  pos   <- str_replace(tag, "<.*$", "")
  feats <- str_extract_all(tag, "<[^<>]+>")
  out   <- paste0(word, "_", pos)
  has_f <- !is.na(tag) & lengths(feats) > 0
  out[has_f] <- paste(out[has_f], vapply(feats[has_f], paste, character(1), collapse = " "))
  out[is.na(tag)] <- raw[is.na(tag)]
  out
}

# ---- Replaying the log -----------------------------------------------------

#' Replay the correction log over the word table
#'
#' Applied in correction_id order, so a later rule acts on the result of an
#' earlier one. Single and slot rows only apply while the token still has the
#' word and tag they were made against; if not (an earlier correction was
#' undone, or an uploaded log no longer fits the data) they are skipped and
#' counted, never forced.
#'
#' @param tok Word table from parse_tagged_units(), all documents, sorted by
#'   doc_id order then position, with a `key` column of paste(doc_id, position)
#' @param log Correction log
#' @return list(tok = patched table, status = tibble(correction_id, n_applied, n_skipped))
replay_corrections <- function(tok, log) {
  status <- tibble(correction_id = integer(), n_applied = integer(), n_skipped = integer())
  if (nrow(log) == 0) return(list(tok = tok, status = status))

  log <- log %>% mutate(.row = row_number()) %>% arrange(correction_id, .row)

  # One hash lookup for every targeted row, rather than one per action
  targeted <- log$scope != "bulk"
  idx_all <- rep(NA_integer_, nrow(log))
  idx_all[targeted] <- match(paste(log$doc_id[targeted], log$position[targeted], sep = "\r"),
                             tok$key)

  tag <- tok$tag
  lower_words <- NULL
  ids <- unique(log$correction_id)
  out <- vector("list", length(ids))

  for (j in seq_along(ids)) {
    rows <- which(log$correction_id == ids[j])

    if (log$scope[rows[1]] == "bulk") {
      r <- rows[1]
      if (isTRUE(log$ignore_case[r])) {
        if (is.null(lower_words)) lower_words <- tolower(tok$word)
        word_hit <- lower_words == tolower(log$word[r])
      } else {
        word_hit <- tok$word == log$word[r]
      }
      hit <- which(word_hit & tag == log$old_tag[r])
      tag[hit] <- log$new_tag[r]
      out[[j]] <- tibble(correction_id = ids[j], n_applied = length(hit), n_skipped = 0L)

    } else {
      idx <- idx_all[rows]
      ok  <- !is.na(idx) & tok$word[idx] == log$word[rows] & tag[idx] == log$old_tag[rows]
      ok[is.na(ok)] <- FALSE
      tag[idx[ok]] <- log$new_tag[rows][ok]
      out[[j]] <- tibble(correction_id = ids[j], n_applied = sum(ok), n_skipped = sum(!ok))
    }
  }

  tok$tag <- tag
  list(tok = tok, status = bind_rows(out))
}

# ---- Searching -----------------------------------------------------------------

#' Starting rows of every n-token window that matches the filters, slot by slot
#'
#' The word and tag filters are split on spaces and aligned with the slots of
#' the window: "in order to" checks slot 1 = in, slot 2 = order, slot 3 = to.
#' "*" skips a slot. Words match whole (or by substring when whole_word is
#' FALSE), ignoring case; tags match by substring, so "VB" finds "VBD<VBD>".
#' A window never crosses a document boundary.
find_window_starts <- function(tok, n, word_parts, tag_parts, whole_word = TRUE) {
  N <- nrow(tok)
  if (N < n) return(integer())
  starts <- seq_len(N - n + 1)
  keep <- tok$doc_id[starts] == tok$doc_id[starts + n - 1]

  for (k in seq_len(n)) {
    ix <- starts + k - 1
    wp <- if (k <= length(word_parts)) word_parts[k] else "*"
    tp <- if (k <= length(tag_parts))  tag_parts[k]  else "*"
    if (wp != "*") {
      keep <- keep & if (whole_word) {
        tolower(tok$word[ix]) == tolower(wp)
      } else {
        str_detect(tok$word[ix], fixed(wp, ignore_case = TRUE))
      }
    }
    if (tp != "*") {
      keep <- keep & str_detect(tok$tag[ix], fixed(tp, ignore_case = TRUE))
    }
  }
  starts[keep %in% TRUE]
}

split_filter <- function(x) {
  x <- trimws(x %||% "")
  if (!nzchar(x)) character() else str_split(x, "\\s+")[[1]]
}

#' Words to show for each row: the word, or the raw token where a token
#' couldn't be split into word and tag
display_words <- function(tok) coalesce(tok$word, tok$raw)

#' Concordance context on one side of each row in `idx`
#'
#' Up to `width` words before (direction = -1) or after (direction = 1),
#' never crossing into another document. Vectorised over idx, so building
#' context for every filtered row stays fast on a large corpus.
#'
#' @param words display_words(tok), passed in so it's computed once
side_context <- function(tok, idx, width, direction, words = display_words(tok)) {
  if (length(idx) == 0 || width < 1) return(character(length(idx)))
  N <- nrow(tok)
  parts <- vector("list", width)
  for (k in seq_len(width)) {
    j <- idx + direction * k
    ok <- j >= 1 & j <= N
    ok[ok] <- tok$doc_id[j[ok]] == tok$doc_id[idx[ok]]
    p <- character(length(idx))
    p[ok] <- words[j[ok]]
    parts[[k]] <- p
  }
  if (direction < 0) parts <- rev(parts)
  str_squish(do.call(paste, parts))
}

#' The nearest word to the left or right of each row (lower case), or NA at a
#' document edge. Used to sort concordance lines by L1 / R1.
neighbour_word <- function(tok, idx, direction, words = display_words(tok)) {
  j <- idx + direction
  ok <- j >= 1 & j <= nrow(tok)
  ok[ok] <- tok$doc_id[j[ok]] == tok$doc_id[idx[ok]]
  out <- rep(NA_character_, length(idx))
  out[ok] <- tolower(words[j[ok]])
  out
}

#' Context strings for target rows: `width` words either side, same
#' document only, with the target word in [brackets]. Stored in the log.
token_context <- function(tok, idx, width = 5) {
  words <- display_words(tok)
  str_squish(paste(side_context(tok, idx, width, -1, words),
                   paste0("[", words[idx], "]"),
                   side_context(tok, idx, width, 1, words)))
}

# Above this many rows the Token Browser leaves out the context columns
# (filter further to see them)
CONTEXT_MAX_ROWS <- 250000

# ---- Rescoring -----------------------------------------------------------------

#' Rescore every document after corrections, the same way processingServer()
#' does: count_features() and calculate_dimensions() per text, then the
#' corpus-level TTR policy and text type classification.
#'
#' All texts are rescored, not only the changed ones, because
#' apply_ttr_policy() adjusts Dimension 1 in place and its "register_mean"
#' option depends on the whole batch. Unchanged texts get the same scores
#' as before.
#'
#' @param processed_data processed_data from the processing run
#' @param units_by_doc Named list of per-word token vectors, one per doc_id
#' @param settings Settings of the processing run (see processingServer())
#' @param progress Optional function(i, n) called per text
rescore_documents <- function(processed_data, units_by_doc, settings = NULL,
                              progress = NULL) {
  s <- modifyList(
    list(normalize_per = 100, use_deflated = TRUE, ttr_window = 400,
         ttr_method = "first", ttr_short = "include"),
    settings %||% list()
  )
  dim_cols <- paste0("Dimension", 1:5)
  out <- processed_data
  ok <- which(!is.na(out$tagged_text))

  for (k in seq_along(ok)) {
    i <- ok[k]
    if (!is.null(progress)) progress(k, length(ok))
    units  <- units_by_doc[[out$doc_id[i]]]
    counts <- count_features(units, per_n_words = s$normalize_per,
                             ttr_window = s$ttr_window, ttr_method = s$ttr_method)
    dims   <- calculate_dimensions(counts, deflated = s$use_deflated)

    if ("n_words" %in% names(out)) out$n_words[i] <- counts$n_words[1]
    for (d in intersect(dim_cols, intersect(names(dims), names(out)))) {
      out[[d]][i] <- dims[[d]][1]
    }
    ttr <- ttr_columns(counts)
    for (cc in intersect(names(ttr), names(out))) out[[cc]][i] <- ttr[[cc]][1]
  }

  out <- out %>% select(-any_of(c("ttr_used", "ttr_note", "closest_text_type")))
  out <- apply_ttr_policy(out, short_policy = s$ttr_short)
  tryCatch(
    add_closest_text_type(out)[[1]],
    error = function(e) {
      warning("Could not classify text types: ", e$message)
      out$closest_text_type <- "unknown"
      out
    }
  )
}

# ---- Server ------------------------------------------------------------------

#' Tag Review Server Module
#'
#' Sits between processingServer() and everything downstream (results, KWIC,
#' export). Returns the SAME shape processingServer() does
#' (processed_data / tagged_texts / is_complete, plus settings / run_id), so
#' it is a drop-in replacement, same pattern as tokenCheckServer(). Until the
#' user applies corrections it passes the processing output through untouched.
#'
#' @param id Module namespace ID
#' @param processing_module Return value of processingServer()
#' @param paren_session The top-level app session (unused for now; kept for
#'   the same interface as the other pipeline modules)
#' @return Reactive returning list(processed_data, tagged_texts, is_complete,
#'   settings, run_id)
tagReviewServer <- function(id, processing_module, paren_session = NULL) {
  moduleServer(id, function(input, output, session) {

    # ---- Which processing run are we reviewing? ----
    # processing_module() invalidates on every log message, so the module
    # keys everything on the run instead: a new run means a new log. Uses
    # the run_id processingServer() returns, or a fingerprint of the data for
    # an older processingServer() without one.
    run_key <- function(proc) {
      if (is.null(proc) || !isTRUE(proc$is_complete) || is.null(proc$processed_data)) return(NULL)
      if (!is.null(proc$run_id)) return(paste0("run", proc$run_id))
      d <- proc$processed_data
      paste(d$doc_id, nchar(d$tagged_text), sep = ":", collapse = "|")
    }

    current_run   <- reactiveVal(NULL)   # list(key, processed_data, tagged_texts, settings)
    correction_log <- reactiveVal(empty_correction_log())
    committed     <- reactiveVal(NULL)   # list(key, log, processed_data, tagged_texts)

    observe({
      proc <- processing_module()
      key <- run_key(proc)
      if (identical(key, isolate(current_run()$key))) return()

      had_log <- nrow(isolate(correction_log())) > 0
      current_run(if (is.null(key)) NULL else list(
        key = key,
        processed_data = proc$processed_data,
        tagged_texts = proc$tagged_texts,
        settings = proc$settings
      ))
      correction_log(empty_correction_log())
      committed(NULL)
      if (had_log) {
        showNotification(
          "New processing run: the tag correction log was cleared. Upload a saved log to restore it.",
          type = "warning", duration = 8
        )
      }
    })

    output$data_ready <- reactive(!is.null(current_run()))
    outputOptions(output, "data_ready", suspendWhenHidden = FALSE)

    # ---- Word table for the run (parsed once per run) ----
    base_tokens <- reactive({
      run <- current_run()
      req(run)
      d <- run$processed_data
      stopifnot(!anyDuplicated(d$doc_id))
      tok <- map2_dfr(d$tagged_text, d$doc_id, parse_tagged_units)
      tok$key <- paste(tok$doc_id, tok$position, sep = "\r")
      tok
    })

    # ---- Current state: base table with the log replayed ----
    replayed <- reactive(replay_corrections(base_tokens(), correction_log()))
    current_tokens <- reactive(replayed()$tok)

    observeEvent(current_run(), {
      run <- current_run()
      choices <- if (is.null(run)) character() else run$processed_data$doc_id
      updateSelectInput(session, "filter_doc", choices = c("All" = "", choices))
    }, ignoreNULL = FALSE)

    # ---- Token browser ----
    ngram_n <- reactive(as.integer(input$ngram_size %||% "1"))

    observeEvent(ngram_n(), {
      n <- ngram_n()
      updateSelectInput(session, "slot", choices = setNames(seq_len(n), paste("Slot", seq_len(n))),
                        selected = n)
    })

    # Matching windows: their starting rows in current_tokens()
    window_starts <- reactive({
      tok <- current_tokens()
      n <- ngram_n()
      word_parts <- split_filter(input$filter_word)
      tag_parts  <- split_filter(input$filter_tag)

      validate(
        need(length(word_parts) <= n && length(tag_parts) <= n,
             paste0("The word or tag filter has more tokens than the sequence length (", n,
                    "). Choose a longer sequence or shorten the filter.")),
        need(n == 1 || length(word_parts) + length(tag_parts) > 0,
             "For bigrams and trigrams, enter a word or tag filter first.")
      )

      doc <- input$filter_doc %||% ""
      if (nzchar(doc)) {
        rows <- which(tok$doc_id == doc)
        if (length(rows) == 0) return(integer())
        offset <- rows[1] - 1L
        offset + find_window_starts(tok[rows, ], n, word_parts, tag_parts,
                                    whole_word = isTRUE(input$whole_word))
      } else {
        find_window_starts(tok, n, word_parts, tag_parts, whole_word = isTRUE(input$whole_word))
      }
    })

    context_width <- reactive({
      w <- suppressWarnings(as.integer(input$context_width %||% 6))
      if (is.na(w)) 6L else max(0L, min(w, 15L))
    })

    # One row per token of every match, in concordance form; row_idx points
    # back into current_tokens(). Sorting works on whole matches, so the
    # tokens of a bigram or trigram stay together.
    filtered_token_table <- reactive({
      tok <- current_tokens()
      words <- display_words(tok)
      starts <- window_starts()
      n <- ngram_n()

      sort_by <- input$sort_by %||% "corpus"
      if (sort_by != "corpus" && length(starts) > 1) {
        key <- switch(
          sort_by,
          left  = neighbour_word(tok, starts, -1, words),
          right = neighbour_word(tok, starts + n - 1L, 1, words),
          tag   = do.call(paste, lapply(seq_len(n) - 1L, function(k) tok$tag[starts + k])),
          NULL
        )
        if (!is.null(key)) starts <- starts[order(key, na.last = TRUE, method = "radix")]
      }

      idx <- rep(starts, each = n) + rep(seq_len(n) - 1L, times = length(starts))
      w <- context_width()
      with_context <- length(idx) <= CONTEXT_MAX_ROWS && w > 0

      tibble(
        row_idx   = idx,
        match_num = rep(seq_along(starts), each = n),
        slot      = rep(seq_len(n), times = length(starts)),
        doc_id    = tok$doc_id[idx],
        position  = tok$position[idx],
        left      = if (with_context) side_context(tok, idx, w, -1, words) else rep(NA_character_, length(idx)),
        word      = words[idx],
        tag       = tok$tag[idx],
        right     = if (with_context) side_context(tok, idx, w, 1, words) else rep(NA_character_, length(idx))
      )
    })

    output$match_summary <- renderUI({
      n <- ngram_n()
      n_match <- length(window_starts())
      txt <- if (n == 1) {
        paste0(format(n_match, big.mark = ","), " token", if (n_match != 1) "s")
      } else {
        paste0(format(n_match, big.mark = ","), " match", if (n_match != 1) "es",
               " (", format(n_match * n, big.mark = ","), " tokens)")
      }
      if (n_match * n > CONTEXT_MAX_ROWS && context_width() > 0) {
        txt <- paste0(txt, ". Too many rows to show context: filter further to see it.")
      }
      div(class = "text-muted", style = "font-size: 12px; margin-bottom: 6px;", txt)
    })

    output$token_table <- DT::renderDT({
      dt <- filtered_token_table()
      n <- ngram_n()
      cols <- c(if (n > 1) c("match_num", "slot"), "doc_id", "position",
                if (context_width() > 0) "left", "word", "tag",
                if (context_width() > 0) "right")
      show <- dt[, cols]
      labels <- c(match_num = "Match #", slot = "Slot", doc_id = "Document",
                  position = "Position", left = "Left context", word = "Word",
                  tag = "Tag", right = "Right context")
      col0 <- function(name) which(cols == name) - 1L   # DataTables counts from 0

      col_defs <- list()
      if ("left" %in% cols) {
        col_defs <- list(
          list(targets = col0("left"), className = "dt-right"),
          list(targets = c(col0("left"), col0("right")), orderable = FALSE)
        )
      }

      DT::datatable(
        show, rownames = FALSE,
        colnames = unname(labels[cols]),
        selection = list(mode = "multiple", target = "row"),
        options = list(
          pageLength = 15,
          lengthMenu = list(c(10, 25, 50, 100, -1), c("10", "25", "50", "100", "All")),
          scrollX = TRUE,
          dom = "ltip",
          columnDefs = col_defs
        )
      ) %>%
        DT::formatStyle("word", fontWeight = "bold") %>%
        DT::formatStyle(intersect(c("left", "right"), cols), color = "#666")
    })

    # Prefill the new-tag box with the tag of a single selected row, so a
    # feature-tag edit starts from what's there
    observeEvent(input$token_table_rows_selected, {
      sel <- input$token_table_rows_selected
      if (length(sel) == 1 && !nzchar(trimws(input$single_new_tag %||% ""))) {
        tg <- filtered_token_table()$tag[sel]
        if (!is.na(tg)) updateTextInput(session, "single_new_tag", value = tg)
      }
    })

    # ---- Adding corrections ----
    next_id <- function() {
      log <- correction_log()
      if (nrow(log) == 0) 1L else max(log$correction_id) + 1L
    }

    check_new_tag <- function(tag) {
      if (!nzchar(tag)) {
        showNotification("Enter a new tag first.", type = "warning")
        return(FALSE)
      }
      if (!is_valid_tag(tag)) {
        showNotification(
          paste0("\"", tag, "\" isn't a valid tag. Use a POS tag with optional feature tags ",
                 "and no spaces or underscores, e.g. VB or VBP<PRIV><VPRT>."),
          type = "error", duration = 8
        )
        return(FALSE)
      }
      TRUE
    }

    # Log one action that targets specific rows of current_tokens()
    add_targeted <- function(row_idx, new_tag, scope, note = NA_character_) {
      tok <- current_tokens()
      row_idx <- unique(row_idx)
      row_idx <- row_idx[!is.na(tok$tag[row_idx]) & tok$tag[row_idx] != new_tag]
      if (length(row_idx) == 0) {
        showNotification("Nothing to change: the selected tokens already have that tag (or can't be tagged).",
                         type = "warning")
        return(invisible(0L))
      }
      new_rows <- tibble(
        correction_id = next_id(),
        scope       = scope,
        doc_id      = tok$doc_id[row_idx],
        position    = tok$position[row_idx],
        word        = tok$word[row_idx],
        old_tag     = tok$tag[row_idx],
        new_tag     = new_tag,
        ignore_case = NA,
        note        = note,
        context     = token_context(tok, row_idx),
        timestamp   = Sys.time()
      )
      correction_log(bind_rows(correction_log(), new_rows))
      invisible(length(row_idx))
    }

    observeEvent(input$correct_selected, {
      sel <- input$token_table_rows_selected
      if (length(sel) == 0) {
        showNotification("No rows selected.", type = "warning")
        return()
      }
      new_tag <- trimws(input$single_new_tag %||% "")
      if (!check_new_tag(new_tag)) return()

      n_done <- add_targeted(filtered_token_table()$row_idx[sel], new_tag, "single")
      if (n_done > 0) {
        showNotification(paste0("Corrected ", n_done, " token", if (n_done != 1) "s", "."),
                         type = "message", duration = 4)
        updateTextInput(session, "single_new_tag", value = "")
      }
    })

    observeEvent(input$correct_slot, {
      n <- ngram_n()
      k <- as.integer(input$slot %||% n)
      new_tag <- trimws(input$single_new_tag %||% "")
      if (!check_new_tag(new_tag)) return()

      tbl <- filtered_token_table()
      targets <- tbl$row_idx[tbl$slot == k]
      if (length(targets) == 0) {
        showNotification("No matches to correct.", type = "warning")
        return()
      }
      pattern <- paste(c(
        if (nzchar(trimws(input$filter_word %||% ""))) paste0('words "', trimws(input$filter_word), '"'),
        if (nzchar(trimws(input$filter_tag %||% "")))  paste0('tags "', trimws(input$filter_tag), '"'),
        if (nzchar(input$filter_doc %||% ""))          paste0("in ", input$filter_doc)
      ), collapse = ", ")
      n_done <- add_targeted(targets, new_tag, "slot", note = paste0("slot ", k, " of ", pattern))
      if (n_done > 0) {
        showNotification(paste0("Corrected slot ", k, " in ", n_done, " match",
                                if (n_done != 1) "es", "."),
                         type = "message", duration = 4)
      }
    })

    # ---- Bulk correction ----
    bulk_hits <- reactive({
      w  <- trimws(input$bulk_word %||% "")
      ot <- trimws(input$bulk_old_tag %||% "")
      req(nzchar(w), nzchar(ot))
      tok <- current_tokens()
      word_hit <- if (isTRUE(input$bulk_ignore_case)) tolower(tok$word) == tolower(w) else tok$word == w
      which(word_hit & tok$tag == ot)
    })

    output$bulk_preview <- renderUI({
      hits <- bulk_hits()
      n <- length(hits)
      tok <- current_tokens()
      examples <- if (n > 0) token_context(tok, head(hits, 5)) else character()
      tagList(
        div(class = "text-muted", style = "font-size: 12px;",
            paste0(format(n, big.mark = ","), " matching token", if (n != 1) "s",
                   " across the corpus", if (n > 0) ":" else ".")),
        if (n > 0) tags$ul(
          style = "font-size: 11px; padding-left: 16px; margin-top: 4px;",
          lapply(examples, tags$li),
          if (n > 5) tags$li(class = "text-muted", paste0("... and ", format(n - 5, big.mark = ","), " more"))
        )
      )
    })

    observeEvent(input$apply_bulk, {
      w  <- trimws(input$bulk_word %||% "")
      ot <- trimws(input$bulk_old_tag %||% "")
      nt <- trimws(input$bulk_new_tag %||% "")
      if (!nzchar(w) || !nzchar(ot)) {
        showNotification("Fill in the word and its current tag.", type = "warning")
        return()
      }
      if (!check_new_tag(nt)) return()
      if (identical(ot, nt)) {
        showNotification("The new tag is the same as the current tag.", type = "warning")
        return()
      }
      n_match <- length(bulk_hits())
      if (n_match == 0) {
        showNotification("No matching tokens found.", type = "warning")
        return()
      }

      correction_log(bind_rows(correction_log(), tibble(
        correction_id = next_id(), scope = "bulk", doc_id = NA_character_,
        position = NA_integer_, word = w, old_tag = ot, new_tag = nt,
        ignore_case = isTRUE(input$bulk_ignore_case), note = NA_character_,
        context = NA_character_, timestamp = Sys.time()
      )))

      showNotification(paste0("Applied to ", n_match, " matching token", if (n_match != 1) "s", "."),
                       type = "message", duration = 4)
      updateTextInput(session, "bulk_word", value = "")
      updateTextInput(session, "bulk_old_tag", value = "")
      updateTextInput(session, "bulk_new_tag", value = "")
    })

    # ---- Correction log: one row per action ----
    log_summary_table <- reactive({
      log <- correction_log()
      if (nrow(log) == 0) {
        return(tibble(correction_id = integer(), scope = character(), target = character(),
                      change = character(), n_applied = integer(), n_skipped = integer(),
                      timestamp = as.POSIXct(character())))
      }
      log %>%
        group_by(correction_id) %>%
        summarise(
          scope = first(scope),
          target = case_when(
            first(scope) == "bulk" ~ paste0("all ", first(word), " (", first(old_tag), ")",
                                            if_else(isTRUE(first(ignore_case)), ", any case", "")),
            first(scope) == "slot" ~ first(note),
            n() == 1 ~ paste0(first(doc_id), " @", first(position), ": ", first(context)),
            TRUE ~ paste0(n(), " selected tokens: ", paste(unique(word), collapse = ", "))
          ),
          change = paste0(paste(unique(old_tag), collapse = " / "), " → ", first(new_tag)),
          timestamp = first(timestamp),
          .groups = "drop"
        ) %>%
        left_join(replayed()$status, by = "correction_id") %>%
        select(correction_id, scope, target, change, n_applied, n_skipped, timestamp) %>%
        arrange(correction_id)
    })

    output$log_summary <- renderUI({
      n_actions <- nrow(log_summary_table())
      cm <- committed()
      up_to_date <- !is.null(cm) && identical(cm$log, correction_log())

      status <- if (n_actions == 0 && is.null(cm)) {
        div(class = "text-muted", "No corrections yet. Results show the tagger output as processed.")
      } else if (up_to_date) {
        div(class = "alert alert-success", style = "padding: 8px 12px;",
            paste0(n_actions, " correction", if (n_actions != 1) "s", " recorded. ",
                   "Results, KWIC and Export reflect all of them."))
      } else {
        div(class = "alert alert-warning", style = "padding: 8px 12px;",
            paste0(n_actions, " correction", if (n_actions != 1) "s", " recorded. ",
                   "Results, KWIC and Export don't reflect the latest changes yet: ",
                   "click \"Apply corrections to results\"."))
      }

      skipped <- sum(log_summary_table()$n_skipped, na.rm = TRUE)
      tagList(
        status,
        if (skipped > 0) div(
          class = "text-warning", style = "font-size: 12px;",
          paste0(skipped, " targeted token", if (skipped != 1) "s are" else " is",
                 " being skipped because the word or tag no longer matches what the correction ",
                 "was made against (usually because an earlier correction was undone). ",
                 "See the Skipped column.")
        )
      )
    })

    output$log_table <- DT::renderDT({
      DT::datatable(
        log_summary_table(), rownames = FALSE,
        colnames = c("ID", "Scope", "Target", "Change", "Applied", "Skipped", "Made at"),
        selection = list(mode = "multiple", target = "row"),
        options = list(pageLength = 10, scrollX = TRUE, dom = "ftip")
      ) %>%
        DT::formatDate("timestamp", method = "toLocaleTimeString")
    })

    observeEvent(input$undo_selected, {
      sel <- input$log_table_rows_selected
      if (length(sel) == 0) {
        showNotification("No log entries selected.", type = "warning")
        return()
      }
      ids <- log_summary_table()$correction_id[sel]
      correction_log(correction_log() %>% filter(!correction_id %in% ids))
      showNotification(paste0("Undid ", length(ids), " correction", if (length(ids) != 1) "s", "."),
                       type = "message", duration = 4)
    })

    # ---- Save / restore the log ----
    output$download_log <- downloadHandler(
      filename = function() paste0("tag_corrections_", format(Sys.time(), "%Y%m%d_%H%M"), ".csv"),
      content = function(file) readr::write_csv(correction_log(), file, na = ""),
      contentType = "text/csv"
    )

    observeEvent(input$upload_log, {
      req(input$upload_log, current_run())
      up <- tryCatch(
        readr::read_csv(input$upload_log$datapath, col_types = readr::cols(.default = "c"),
                        na = c("", "NA")),
        error = function(e) NULL
      )
      missing <- setdiff(LOG_REQUIRED_COLS, names(up %||% tibble()))
      if (is.null(up) || length(missing) > 0) {
        showNotification(
          paste0("That file isn't a tag correction log",
                 if (length(missing) > 0) paste0(" (missing: ", paste(missing, collapse = ", "), ")"), "."),
          type = "error", duration = 8
        )
        return()
      }

      for (cc in setdiff(names(empty_correction_log()), names(up))) up[[cc]] <- NA
      up <- up %>%
        transmute(
          correction_id = as.integer(correction_id),
          scope = scope, doc_id = doc_id, position = as.integer(position),
          word = word, old_tag = old_tag, new_tag = new_tag,
          ignore_case = as.logical(ignore_case), note = note, context = context,
          timestamp = suppressWarnings(as.POSIXct(timestamp))
        )

      bad <- !up$scope %in% c("single", "slot", "bulk") | is.na(up$correction_id) |
        !is_valid_tag(up$new_tag) | is.na(up$word) | is.na(up$old_tag) |
        (up$scope != "bulk" & (is.na(up$doc_id) | is.na(up$position)))
      if (any(bad)) {
        showNotification(paste0("Left out ", sum(bad), " malformed row", if (sum(bad) != 1) "s",
                                " of the uploaded log."), type = "warning", duration = 8)
        up <- up[!bad, ]
      }
      if (nrow(up) == 0) return()

      # Renumber so the uploaded actions follow the current ones, in order
      up$correction_id <- match(up$correction_id, sort(unique(up$correction_id))) + next_id() - 1L
      correction_log(bind_rows(correction_log(), up))

      st <- replayed()$status %>% filter(correction_id %in% up$correction_id)
      showNotification(
        paste0("Restored ", n_distinct(up$correction_id), " correction",
               if (n_distinct(up$correction_id) != 1) "s", ": ",
               sum(st$n_applied), " token change", if (sum(st$n_applied) != 1) "s", " applied",
               if (sum(st$n_skipped) > 0) paste0(", ", sum(st$n_skipped),
                                                 " skipped because the word or tag no longer matches"),
               "."),
        type = if (sum(st$n_skipped) > 0) "warning" else "message", duration = 10
      )
    })

    # ---- Apply corrections downstream ----
    observeEvent(input$apply_to_results, {
      run <- current_run()
      req(run)
      log <- correction_log()

      if (nrow(log) == 0) {
        committed(NULL)   # pass the original processing output straight through
        showNotification("No corrections: results show the original tagger output.",
                         type = "message", duration = 4)
        return()
      }

      base <- base_tokens()
      tok  <- current_tokens()
      changed_rows <- which(!is.na(tok$tag) & tok$tag != base$tag)
      changed_docs <- unique(tok$doc_id[changed_rows])

      data <- run$processed_data
      units_by_doc <- run$tagged_texts
      for (did in data$doc_id) {
        if (is.null(units_by_doc[[did]])) {
          tt <- data$tagged_text[data$doc_id == did]
          if (!is.na(tt)) units_by_doc[[did]] <- str_split(tt, "\\s+")[[1]]
        }
      }
      for (did in changed_docs) {
        rows <- tok$doc_id == did
        units <- rebuild_units(tok$word[rows], tok$tag[rows], tok$raw[rows])
        units_by_doc[[did]] <- units
        data$tagged_text[data$doc_id == did] <- paste(units, collapse = " ")
      }

      rescored <- withProgress(message = "Rescoring texts", value = 0, {
        rescore_documents(data, units_by_doc, run$settings,
                          progress = function(i, n) setProgress(i / n, detail = paste(i, "of", n)))
      })

      committed(list(key = run$key, log = log, processed_data = rescored,
                     tagged_texts = units_by_doc))
      showNotification(
        paste0("Applied ", n_distinct(log$correction_id), " correction",
               if (n_distinct(log$correction_id) != 1) "s", " (", length(changed_rows),
               " token", if (length(changed_rows) != 1) "s", " in ", length(changed_docs),
               " text", if (length(changed_docs) != 1) "s", ") and rescored the corpus."),
        type = "message", duration = 6
      )
    })

    # ---- Module return: same shape as processingServer() ----
    return(reactive({
      proc <- processing_module()
      cm <- committed()
      if (is.null(cm) || !identical(cm$key, run_key(proc))) return(proc)
      list(
        processed_data = cm$processed_data,
        tagged_texts   = cm$tagged_texts,
        is_complete    = TRUE,
        settings       = proc$settings,
        run_id         = proc$run_id
      )
    }))
  })
}
