# =============================================================================
# modules/ui_tagreview.R
# Tag Review UI Module (fixtagging)
# =============================================================================

#' Tag Review UI
#'
#' @param id Module namespace ID
#' @return Shiny UI elements
tagReviewUI <- function(id) {
  ns <- NS(id)

  tagList(

    conditionalPanel(
      condition = paste0("!output['", ns("data_ready"), "']"),
      div(
        class = "alert alert-warning",
        icon("exclamation-triangle"),
        " Tag review is only available after processing your texts. Please go to the ",
        tags$strong("Process & Tag"), " tab first."
      )
    ),

    conditionalPanel(
      condition = paste0("output['", ns("data_ready"), "']"),

      fluidRow(

        box(
          title = "🔎 Token Browser",
          width = 12,
          status = "primary",
          solidHeader = TRUE,

          p(class = "text-muted", style = "font-size: 12px;",
            "Each row is one word with its full tag: the POS tag followed by any feature tags, ",
            "e.g. ", tags$code("think  VBP<PRIV><VPRT>"), ". A correction replaces the whole tag. ",
            "Changing the POS tag does not re-run the feature tagger, so edit the feature tags ",
            "too where they should change, e.g. ", tags$code("NN<NN>"), " → ",
            tags$code("VB<VPRT>"), "."),

          fluidRow(
            column(3, selectInput(ns("filter_doc"), "Document:", choices = c("All" = ""))),
            column(3, selectInput(ns("ngram_size"), "Sequence length:",
                                  choices = c("Single token" = "1", "Bigram" = "2", "Trigram" = "3"),
                                  selected = "1")),
            column(3, textInput(ns("filter_word"), "Word(s):", placeholder = "e.g. in order to")),
            column(3, textInput(ns("filter_tag"), "Tag(s) contain:", placeholder = "e.g. * * TO"))
          ),
          fluidRow(
            column(4, br(), checkboxInput(ns("whole_word"), "Match whole words (ignoring case)", value = TRUE)),
            column(4, selectInput(ns("sort_by"), "Sort lines by:",
                                  choices = c("Corpus order" = "corpus",
                                              "Word to the left (L1)" = "left",
                                              "Word to the right (R1)" = "right",
                                              "Tag" = "tag"),
                                  selected = "corpus")),
            column(4, numericInput(ns("context_width"), "Context (words each side):",
                                   value = 6, min = 0, max = 15, step = 1))
          ),
          p(class = "text-muted", style = "font-size: 11px;",
            "For bigrams and trigrams, the filters line up with the slots of the sequence: word filter ",
            tags$code("in order to"), " checks slot 1 = in, slot 2 = order, slot 3 = to. Use ",
            tags$code("*"), " to leave a slot open, e.g. tag filter ", tags$code("* * TO"), ". ",
            "Tags match by substring, so ", tags$code("VB"), " also finds ", tags$code("VBD<VBD>"),
            ". Matches never span two documents. For bigrams and trigrams, sorting moves whole ",
            "matches (by the word before or after the match, or the tag sequence)."),

          uiOutput(ns("match_summary")),
          DT::DTOutput(ns("token_table")),

          hr(),

          fluidRow(
            column(4, textInput(ns("single_new_tag"), "New tag:", placeholder = "e.g. VB<VPRT>")),
            column(4, br(), actionButton(ns("correct_selected"), "✏️ Correct Selected Rows",
                                         class = "btn-warning btn-block")),
            column(4,
                   conditionalPanel(
                     condition = paste0("input['", ns("ngram_size"), "'] != '1'"),
                     selectInput(ns("slot"), "Slot:", choices = c("Slot 3" = "3"), selected = "3"),
                     actionButton(ns("correct_slot"), "🎯 Correct This Slot in All Matches",
                                  class = "btn-warning btn-block")
                   ))
          ),
          p(class = "text-muted", style = "font-size: 11px;",
            "Select one or more rows to correct those exact tokens. With a bigram or trigram filter, ",
            "\"Correct This Slot\" fixes the chosen slot in every match listed, e.g. the ",
            tags$code("to"), " in every ", tags$code("in order to"), ". Selecting a single row fills ",
            "in its current tag as a starting point.")
        )
      ),

      fluidRow(

        box(
          title = "🔁 Bulk Correction",
          width = 4,
          status = "warning",
          solidHeader = TRUE,

          p(class = "text-muted", style = "font-size: 12px;",
            "Fix every token with a given word and tag across the whole corpus. Check the examples ",
            "below before applying: ambiguous words are usually better fixed by context in the ",
            "Token Browser."),

          textInput(ns("bulk_word"), "Word:", placeholder = "e.g. study"),
          checkboxInput(ns("bulk_ignore_case"), "Ignore case (study, Study, STUDY)", value = FALSE),
          textInput(ns("bulk_old_tag"), "Current tag (exact):", placeholder = "e.g. NN<NN>"),
          textInput(ns("bulk_new_tag"), "New tag:", placeholder = "e.g. VB<VPRT>"),

          actionButton(ns("apply_bulk"), "🔁 Apply to All Matching", class = "btn-warning btn-block"),

          br(),
          uiOutput(ns("bulk_preview"))
        ),

        box(
          title = "📋 Correction Log",
          width = 8,
          status = "info",
          solidHeader = TRUE,
          collapsible = TRUE,

          uiOutput(ns("log_summary")),

          actionButton(ns("apply_to_results"), "✅ Apply corrections to results",
                       class = "btn-success"),
          p(class = "text-muted", style = "font-size: 11px; margin-top: 6px;",
            "Rebuilds the tagged text of the corrected documents and rescores every text with the ",
            "settings of the processing run, so Results, KWIC and Export use the corrected tags. ",
            "Until then they show the tagger output as processed."),

          hr(),

          DT::DTOutput(ns("log_table")),
          p(class = "text-muted", style = "font-size: 11px;",
            "One row per action. Corrections are replayed in ID order, and a targeted correction is ",
            "only applied while the token still has the word and tag it was made against; otherwise it ",
            "is counted under Skipped."),

          br(),
          fluidRow(
            column(4,
                   actionButton(ns("undo_selected"), "↩️ Undo Selected", class = "btn-danger btn-sm")
            ),
            column(4,
                   fileInput(ns("upload_log"), NULL, accept = ".csv",
                             buttonLabel = "Restore log (CSV)...", placeholder = "No file")
            ),
            column(4, style = "text-align: right;",
                   downloadButton(ns("download_log"), "Download Correction Log (CSV)",
                                  class = "btn-info btn-sm")
            )
          ),
          p(class = "text-muted", style = "font-size: 11px;",
            "The log is lost when the app closes or a new processing run starts, so download it to ",
            "keep your corrections. Restoring a log re-applies it to the current run, adding to any ",
            "corrections already made; entries that no longer fit the data are skipped.")
        )
      )
    )
  )
}
