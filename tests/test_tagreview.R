# Tests for the tag review module helpers and server.
# Run from the project root: Rscript tests/test_tagreview.R
suppressMessages({library(shiny);library(dplyr);library(stringr);library(tibble);library(purrr);library(tidyr);library(data.table);library(testthat)})
`%||%` <- function(a, b) if (is.null(a)) b else a
src <- "."  # run from the project root: Rscript tests/test_tagreview.R
sh <- readRDS(file.path(src,"data/sh.rds")); biber_base <- readRDS(file.path(src,"data/biber_base.rds"))
invisible(capture.output(source(file.path(src,"R/01_utils.R")), source(file.path(src,"R/03_analysis.R"))))
source(file.path(src, "modules/server_tagreview.R")); source(file.path(src, "modules/ui_tagreview.R"))

pos1 <- c("I_PRP","think_VBP","that_IN","the_DT","study_NN","was_VBD","done_VBN","in_IN","order_NN","to_TO","help_VB","students_NNS","._.")
pos2 <- c("We_PRP","study_NN","in_IN","order_NN","to_TO","learn_VB","._.","Study_NN","hard_RB","._.")
d1 <- suppressMessages(capture.output(x1 <- dtag_all(pos1))); d2 <- capture.output(x2 <- dtag_all(pos2))
tt <- list(A = x1, B = x2)
mk_row <- function(id, units) {
  counts <- count_features(units); dims <- calculate_dimensions(counts)
  dims %>% mutate(doc_id = id, metadata = "m", n_words = counts$n_words[1],
                  tagged_text = paste(units, collapse = " "), .before = 1) %>% bind_cols(ttr_columns(counts))
}
pd <- bind_rows(mk_row("A", x1), mk_row("B", x2))
pd <- apply_ttr_policy(pd, "include"); pd <- add_closest_text_type(pd)[[1]]

test_that("parse / rebuild round trip", {
  u <- parse_tagged_units(pd$tagged_text[1], "A")
  expect_equal(nrow(u), length(x1))
  expect_equal(u$word[2], "think"); expect_equal(u$tag[2], "VBP<PRIV><VPRT>")
  expect_equal(u$tag[13], ".")
  expect_equal(rebuild_units(u$word, u$tag, u$raw), x1)
  m <- parse_tagged_units("study_NN<NN> <X> odd __", "Z")
  expect_equal(m$tag[1], "NN<NN><X>"); expect_true(is.na(m$tag[2])); expect_equal(rebuild_units(m$word,m$tag,m$raw), c("study_NN <NN> <X>","odd","__"))
  lead <- parse_tagged_units("<X> a_DT", "Z"); expect_equal(rebuild_units(lead$word, lead$tag, lead$raw), c("<X>","a_DT"))
})

test_that("tag validation", {
  expect_true(all(is_valid_tag(c("VB","VBP<PRIV><VPRT>","PRP$","."))))
  expect_false(any(is_valid_tag(c("NN <NN>","NN_X","", NA, "<NN>"))))
})

test_that("window search aligns slots", {
  tok <- map2_dfr(pd$tagged_text, pd$doc_id, parse_tagged_units)
  s <- find_window_starts(tok, 3, c("in","order","to"), character())
  expect_equal(length(s), 2)
  expect_equal(length(find_window_starts(tok, 3, c("*","*","to"), character())), 2)
  expect_equal(length(find_window_starts(tok, 2, character(), c("NN","IN"))), 1)  # "study in" (B)
  expect_equal(length(find_window_starts(tok, 1, "study", character())), 3)
  expect_equal(length(find_window_starts(tok, 1, "stud", character(), whole_word = FALSE)), 4)  # + students
  # no cross-document window: last token of A "." + first of B "We"
  expect_equal(length(find_window_starts(tok, 2, c(".","we"), character())), 0)
})

test_that("replay order, skipping, bulk", {
  tok <- map2_dfr(pd$tagged_text, pd$doc_id, parse_tagged_units); tok$key <- paste(tok$doc_id, tok$position, sep="\r")
  log <- empty_correction_log() %>% bind_rows(
    tibble(correction_id=1L, scope="bulk", word="study", old_tag="NN<NN>", new_tag="VB", ignore_case=FALSE),
    tibble(correction_id=2L, scope="single", doc_id="B", position=2L, word="study", old_tag="VB", new_tag="VBP<VPRT>"),
    tibble(correction_id=3L, scope="single", doc_id="A", position=5L, word="study", old_tag="NN<NN>", new_tag="JJ"))
  r <- replay_corrections(tok, log)
  expect_equal(r$tok$tag[tok$doc_id=="A" & tok$position==5], "VB")       # bulk hit; #3 skipped
  expect_equal(r$tok$tag[tok$doc_id=="B" & tok$position==2], "VBP<VPRT>")
  expect_equal(r$tok$tag[tok$doc_id=="B" & tok$position==8], "NN<NN>")  # "Study": case-sensitive
  expect_equal(r$status$n_applied, c(2L,1L,0L)); expect_equal(r$status$n_skipped, c(0L,0L,1L))
  r2 <- replay_corrections(tok, log %>% filter(correction_id != 1))     # undo the bulk rule
  expect_equal(r2$status$n_skipped, c(1L, 0L))
  expect_equal(r2$tok$tag[tok$doc_id=="A" & tok$position==5], "JJ")
})

test_that("concordance context stays inside one document", {
  tok <- map2_dfr(pd$tagged_text, pd$doc_id, parse_tagged_units)
  words <- display_words(tok)
  i <- which(tok$doc_id == "A" & tok$position == 10)            # "to" in A
  expect_equal(side_context(tok, i, 3, -1, words), "done in order")
  expect_equal(side_context(tok, i, 3, 1, words), "help students .")
  last_a <- max(which(tok$doc_id == "A")); first_b <- min(which(tok$doc_id == "B"))
  expect_equal(side_context(tok, last_a, 4, 1, words), "")           # no spill into B
  expect_equal(side_context(tok, first_b, 4, -1, words), "")         # no spill back into A
  expect_equal(neighbour_word(tok, c(i, first_b), -1, words), c("order", NA))
  expect_equal(token_context(tok, i, 2), "in order [to] help students")
})

test_that("rescoring unchanged texts reproduces the processing scores", {
  re <- rescore_documents(pd, tt, list())
  expect_equal(re %>% select(-any_of("closest_text_type")), pd %>% select(-any_of("closest_text_type")), ignore_attr = TRUE)
  expect_equal(re$closest_text_type, pd$closest_text_type)
})

test_that("module end to end", {
  proc_rv <- reactiveVal(list(processed_data = pd, tagged_texts = tt, is_complete = TRUE,
                              settings = list(normalize_per = 100, use_deflated = TRUE, ttr_window = 400,
                                              ttr_method = "first", ttr_short = "include"), run_id = 1L))
  testServer(tagReviewServer, args = list(processing_module = proc_rv), {
    session$setInputs(ngram_size = "3", filter_word = "in order to", filter_tag = "", filter_doc = "",
                      whole_word = TRUE, slot = "3", single_new_tag = "IN<PIN>")
    expect_equal(nrow(filtered_token_table()), 6)
    session$setInputs(context_width = 2)
    expect_equal(filtered_token_table()$left[3], "in order")         # row for "to" in A
    expect_equal(filtered_token_table()$right[3], "help students")
    # sorting by R1 keeps each trigram's rows together and in slot order
    session$setInputs(sort_by = "right")
    ft <- filtered_token_table()
    expect_equal(ft$slot, c(1, 2, 3, 1, 2, 3))
    expect_equal(ft$doc_id[1], "A")                                    # "help" < "learn"
    session$setInputs(sort_by = "left")
    expect_equal(filtered_token_table()$doc_id[1], "A")                # "done" < "study"
    session$setInputs(sort_by = "corpus")
    session$setInputs(correct_slot = 1)
    expect_equal(nrow(correction_log()), 2); expect_equal(unique(correction_log()$correction_id), 1L)
    expect_match(correction_log()$context[1], "\\[to\\]")
    # nothing downstream yet
    expect_identical(session$returned()$processed_data, pd)
    # bad tag rejected
    session$setInputs(ngram_size = "1", filter_word = "study", single_new_tag = "VB <VPRT>")
    session$setInputs(token_table_rows_selected = 1, correct_selected = 1)
    expect_equal(nrow(correction_log()), 2)
    session$setInputs(bulk_word = "study", bulk_old_tag = "NN<NN>", bulk_new_tag = "VB<VPRT>", bulk_ignore_case = TRUE)
    expect_equal(length(bulk_hits()), 3)
    session$setInputs(apply_bulk = 1)
    expect_equal(max(correction_log()$correction_id), 2L)
    session$setInputs(apply_to_results = 1)
    out <- session$returned()
    expect_false(grepl("to_TO", out$processed_data$tagged_text[1]))
    expect_true(grepl("to_IN <PIN> help_VB", out$processed_data$tagged_text[1], fixed = TRUE))
    expect_true(grepl("study_VB <VPRT>", out$processed_data$tagged_text[2], fixed = TRUE))
    expect_false(isTRUE(all.equal(out$processed_data$Dimension1, pd$Dimension1)))
    expect_equal(out$tagged_texts$A[10], "to_IN <PIN>")
    # undo everything + apply -> original passes through
    session$setInputs(log_table_rows_selected = 1:2, undo_selected = 1)
    expect_equal(nrow(correction_log()), 0)
    session$setInputs(apply_to_results = 2)
    expect_identical(session$returned()$processed_data, pd)
    # new run resets
    session$setInputs(single_new_tag = "JJ", token_table_rows_selected = 1, correct_selected = 2)
    expect_equal(nrow(correction_log()), 1)
    p <- proc_rv(); p$run_id <- 2L; proc_rv(p); session$flushReact()
    expect_equal(nrow(correction_log()), 0)
    # same run, new list object (log message churn) does not reset
    session$setInputs(single_new_tag = "JJ", token_table_rows_selected = 1, correct_selected = 3)
    proc_rv(modifyList(proc_rv(), list(extra = Sys.time()))); session$flushReact()
    expect_equal(nrow(correction_log()), 1)
  })
})
