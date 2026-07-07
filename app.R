# =============================================================================
# Good Statistical Practice (GSP) — MCQ Assessment  |  Shiny App
# -----------------------------------------------------------------------------
# Candidates enter their name, answer multiple-choice questions on Good
# Statistical Practice, and receive a mark. A score of 80% or higher passes and
# unlocks a downloadable "Good Statistical Practice Certificate" carrying the
# candidate's name, the issue date, and a validity of one year.
#
# Run:      shiny::runApp("app.R")     (or open in RStudio -> Run App)
# Requires: install.packages("shiny")
# =============================================================================

library(shiny)

# ---- Configurable settings --------------------------------------------------
PASS_MARK   <- 80                                   # passing percentage
ISSUER_NAME <- "StatsCure - Good Statistical Practice Programme"  # edit freely

# -----------------------------------------------------------------------------
# 1. Question bank (Good Statistical Practice context)
# -----------------------------------------------------------------------------
question_bank <- list(
  list(
    q = "In Good Statistical Practice, when should the Statistical Analysis Plan (SAP) be finalised?",
    opts = c("After inspecting the outcome data", "Before unblinding the treatment allocation",
             "Only once the manuscript is drafted", "Whenever the reviewer requests it"),
    correct = 2, topic = "Pre-specification",
    exp = "Locking the SAP before unblinding prevents data-driven analytic choices that would inflate the false-positive rate."
  ),
  list(
    q = "The ICH E9(R1) addendum introduced which framework to define the treatment effect of interest?",
    opts = c("The bootstrap", "The Kaplan-Meier estimator",
             "The estimand framework", "The Bonferroni correction"),
    correct = 3, topic = "Estimands",
    exp = "ICH E9(R1) formalised the estimand framework, aligning the trial objective with how intercurrent events and the population are handled."
  ),
  list(
    q = "Under the intention-to-treat (ITT) principle, participants are analysed according to:",
    opts = c("The treatment they actually received", "The group to which they were randomised",
             "Whether they completed the study", "Their observed outcome"),
    correct = 2, topic = "Trial conduct",
    exp = "ITT analyses everyone in the arm they were randomised to, preserving randomisation and guarding against attrition bias."
  ),
  list(
    q = "Which practice most directly undermines the integrity of a confirmatory analysis?",
    opts = c("Reporting confidence intervals", "Pre-registering the protocol",
             "Selectively reporting only significant outcomes", "Checking model assumptions"),
    correct = 3, topic = "Reporting integrity",
    exp = "Outcome switching / selective reporting hides the full set of tests performed and badly distorts the evidence."
  ),
  list(
    q = "\"HARKing\" refers to:",
    opts = c("Hypothesising After the Results are Known", "Handling All Rows with K-imputation",
             "Halting A Randomised Kohort", "Hierarchical Adaptive Randomised K-testing"),
    correct = 1, topic = "Research integrity",
    exp = "HARKing presents a post-hoc hypothesis suggested by the data as if it were pre-specified, inflating apparent significance."
  ),
  list(
    q = "What is the recommended handling of missing data in a confirmatory trial?",
    opts = c("Complete-case analysis only", "Always use last-observation-carried-forward",
             "Pre-specify a primary approach and assess robustness with sensitivity analyses",
             "Delete incomplete records without comment"),
    correct = 3, topic = "Missing data",
    exp = "Good practice pre-specifies a principled primary method and probes the missingness assumptions with sensitivity analyses."
  ),
  list(
    q = "To control the family-wise error rate across multiple primary endpoints, a statistician would use:",
    opts = c("A larger effect size", "A multiplicity adjustment such as hierarchical testing",
             "A one-sided test", "Post-hoc subgroup analysis"),
    correct = 2, topic = "Multiplicity",
    exp = "Testing several endpoints raises the chance of a spurious finding; a pre-specified multiplicity strategy keeps the overall error controlled."
  ),
  list(
    q = "The ALCOA principles for data integrity require data to be:",
    opts = c("Anonymous, Large, Coded, Open, Automated",
             "Attributable, Legible, Contemporaneous, Original, Accurate",
             "Aggregated, Linked, Cleaned, Ordered, Archived",
             "Adjusted, Labelled, Continuous, Observed, Averaged"),
    correct = 2, topic = "Data integrity",
    exp = "ALCOA (Attributable, Legible, Contemporaneous, Original, Accurate) underpins trustworthy source data and audit trails."
  ),
  list(
    q = "Good Statistical Practice recommends reporting effect estimates with:",
    opts = c("Only a p-value", "Point estimates accompanied by confidence intervals",
             "Only whether p < 0.05", "The raw data alone"),
    correct = 2, topic = "Reporting",
    exp = "A point estimate with its confidence interval communicates both the magnitude and the precision of an effect."
  ),
  list(
    q = "A key reason to pre-register an analysis is to:",
    opts = c("Guarantee statistical significance",
             "Distinguish confirmatory from exploratory findings and curb selective reporting",
             "Avoid needing a control group", "Increase the observed effect size"),
    correct = 2, topic = "Pre-registration",
    exp = "Pre-registration fixes the confirmatory hypotheses in advance, separating them clearly from exploratory, data-generated ones."
  ),
  list(
    q = "Which reporting guideline is designed specifically for randomised controlled trials?",
    opts = c("STROBE", "PRISMA", "CONSORT", "ARRIVE"),
    correct = 3, topic = "Reporting guidelines",
    exp = "CONSORT governs RCT reporting; STROBE is for observational studies and PRISMA for systematic reviews."
  ),
  list(
    q = "Sample size and statistical power should be justified:",
    opts = c("After data collection", "A priori, during study design",
             "Only if the result is non-significant", "By the journal reviewer"),
    correct = 2, topic = "Study design",
    exp = "An a priori power calculation ensures the study can realistically detect a clinically meaningful effect."
  ),
  list(
    q = "Reproducibility of a statistical analysis is best supported by:",
    opts = c("Keeping code private and undocumented",
             "Version-controlled, documented, shareable analysis code and data",
             "Running the analysis once and deleting the script",
             "Manually copying results into the report"),
    correct = 2, topic = "Reproducibility",
    exp = "Documented, version-controlled code lets an independent analyst regenerate every result from the raw data."
  ),
  list(
    q = "\"p-hacking\" describes:",
    opts = c("Correctly powering a study", "Reporting a confidence interval",
             "Trying multiple analyses or subsets until p < 0.05 appears",
             "Adjusting for multiplicity"),
    correct = 3, topic = "Research integrity",
    exp = "p-hacking exploits analytic flexibility to manufacture significance, producing findings that fail to replicate."
  ),
  list(
    q = "In Good Statistical Practice, the role of the trial statistician emphasises:",
    opts = c("Producing the result the sponsor wants",
             "Independence, objectivity, and pre-specified analysis",
             "Minimising documentation", "Selecting tests after seeing which is significant"),
    correct = 2, topic = "Professional practice",
    exp = "The statistician safeguards scientific validity through independence, transparency, and analyses fixed in advance."
  )
)

n_total <- length(question_bank)

# ---- Date helper: add exactly one year ----
add_one_year <- function(d) {
  lt <- as.POSIXlt(d); lt$year <- lt$year + 1L; as.Date(lt)
}

# -----------------------------------------------------------------------------
# 2. Certificate builder (colourful, self-contained HTML)
# -----------------------------------------------------------------------------
cert_inner <- function(name, pct, issue_txt, valid_txt) {
  paste0(
'<div style="max-width:760px;margin:0 auto;padding:22px;',
  'background:linear-gradient(135deg,#f6d365 0%,#fda085 100%);border-radius:18px;',
  'box-shadow:0 12px 40px rgba(0,0,0,0.3);">',
  '<div style="background:#fffdf7;border:3px double #b8860b;border-radius:12px;',
    'padding:38px 34px;text-align:center;font-family:Georgia,serif;color:#2c2c2c;">',
    '<div style="width:92px;height:92px;margin:0 auto 14px;border-radius:50%;',
      'background:radial-gradient(circle at 30% 30%,#ffe680,#d4af37);color:#5a3d00;',
      'display:flex;flex-direction:column;align-items:center;justify-content:center;',
      'font-weight:bold;box-shadow:0 4px 12px rgba(0,0,0,0.25);">',
      '<span style="font-size:22px;line-height:1;">GSP</span>',
      '<span style="font-size:9px;letter-spacing:1px;">CERTIFIED</span></div>',
    '<div style="font-size:14px;letter-spacing:3px;color:#b8860b;text-transform:uppercase;">',
      'Certificate of Achievement</div>',
    '<div style="font-size:30px;font-weight:bold;color:#1a2a6c;margin:6px 0 18px;">',
      'Good Statistical Practice</div>',
    '<div style="font-size:15px;color:#555;">This is proudly presented to</div>',
    '<div style="font-size:36px;color:#b21f1f;margin:10px auto 6px;',
      'border-bottom:2px solid #d4af37;display:inline-block;padding:0 24px 6px;">',
      name, '</div>',
    '<div style="font-size:15px;color:#444;max-width:560px;margin:16px auto 0;line-height:1.6;">',
      'in recognition of successfully passing the Good Statistical Practice ',
      'assessment with a score of <b>', pct, '%</b>. Congratulations on your ',
      'commitment to rigorous, transparent, and reproducible statistics.</div>',
    '<div style="display:flex;justify-content:space-around;margin-top:30px;',
      'font-size:13px;color:#333;">',
      '<div><b>Issued</b><br>', issue_txt, '</div>',
      '<div><b>Valid until</b><br>', valid_txt, '</div></div>',
    '<div style="margin-top:26px;font-size:12px;color:#777;font-style:italic;">',
      ISSUER_NAME, '</div>',
  '</div></div>')
}

cert_full <- function(name, pct, issue_txt, valid_txt) {
  paste0(
'<!DOCTYPE html><html><head><meta charset="utf-8">',
'<title>Good Statistical Practice Certificate</title></head>',
'<body style="margin:0;padding:34px;background:#eef0f4;">',
cert_inner(name, pct, issue_txt, valid_txt),
'<div style="text-align:center;margin-top:16px;font-family:Arial,sans-serif;',
'color:#666;font-size:12px;">Tip: use your browser Print option and choose ',
'"Save as PDF" to keep a PDF copy.</div></body></html>')
}

# -----------------------------------------------------------------------------
# 3. User interface
# -----------------------------------------------------------------------------
ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { font-family:'Segoe UI',Arial,sans-serif;
           background:linear-gradient(135deg,#667eea 0%,#764ba2 100%);
           min-height:100vh; }
    .quiz-box { max-width:840px; margin:26px auto; padding:30px; background:#fff;
                border-radius:18px; box-shadow:0 14px 46px rgba(0,0,0,0.28); }
    .app-header { background:linear-gradient(90deg,#11998e,#38ef7d); color:#fff;
                  padding:20px; border-radius:14px; text-align:center;
                  margin-bottom:22px; box-shadow:0 6px 18px rgba(0,0,0,0.2); }
    .app-header h1 { margin:0; font-size:26px; font-weight:700; }
    .app-header p  { margin:6px 0 0; font-size:14px; opacity:0.95; }
    .qtext { font-size:19px; font-weight:600; color:#2d2d5a; margin:6px 0 16px; }
    .topic-tag { display:inline-block; background:#ede7ff; color:#6a3fbf;
                 padding:4px 12px; border-radius:20px; font-size:12px;
                 font-weight:600; margin-bottom:10px; }
    .progress-text { color:#444; font-size:13px; margin-bottom:6px; font-weight:600; }
    .shiny-options-group .radio { padding:11px 15px; margin:8px 0;
                 border:1px solid #dcd6f7; border-radius:10px; background:#f8f7ff;
                 transition:all .15s ease; }
    .shiny-options-group .radio:hover { background:#eceaff; border-color:#764ba2; }
    .btn { border:none; border-radius:10px; padding:9px 20px; font-weight:600; }
    .btn-primary { background:linear-gradient(90deg,#667eea,#764ba2); }
    .btn-success { background:linear-gradient(90deg,#11998e,#38ef7d); }
    .btn-nav     { background:#8a7ff0; color:#fff; }
    .banner-pass { background:linear-gradient(90deg,#11998e,#38ef7d); color:#fff;
                   padding:20px; border-radius:14px; text-align:center;
                   margin-bottom:18px; }
    .banner-fail { background:linear-gradient(90deg,#eb3349,#f45c43); color:#fff;
                   padding:20px; border-radius:14px; text-align:center;
                   margin-bottom:18px; }
    .banner-pass h2,.banner-fail h2 { margin:0 0 4px; }
    .review-correct { color:#1a7f37; font-weight:600; }
    .review-wrong   { color:#b02a37; font-weight:600; }
    .review-item    { padding:12px 0; border-bottom:1px solid #eee; }
    h2 { text-align:center; color:#2d2d5a; }
  "))),

  div(class = "quiz-box",
    div(class = "app-header",
        h1("Good Statistical Practice"),
        p("Multiple-choice assessment  \u2022  Pass mark 80%  \u2022  Certificate on success")),
    uiOutput("main_ui")
  )
)

# -----------------------------------------------------------------------------
# 4. Server
# -----------------------------------------------------------------------------
server <- function(input, output, session) {

  rv <- reactiveValues(
    stage   = "start",
    name    = "",
    order   = seq_len(n_total),
    idx     = 1,
    answers = rep(NA_integer_, n_total),
    score = 0, total = 0, pct = 0,
    issue_txt = "", valid_txt = ""
  )

  # ---- UI router ----
  output$main_ui <- renderUI({

    if (rv$stage == "start") {
      tagList(
        h2("Welcome"),
        p("Answer each question on Good Statistical Practice and submit to see your mark. ",
          "You need ", strong(paste0(PASS_MARK, "%")),
          " to pass and unlock your certificate. You may revisit questions before finishing."),
        textInput("cand_name", "Your name:", placeholder = "Enter your full name"),
        checkboxInput("shuffle", "Shuffle question order", value = TRUE),
        actionButton("start_btn", "Start assessment", class = "btn btn-primary")
      )

    } else if (rv$stage == "quiz") {
      pos <- rv$idx
      qid <- rv$order[pos]
      q   <- question_bank[[qid]]
      chosen <- rv$answers[qid]
      pct_done <- round(100 * pos / length(rv$order))

      tagList(
        div(class = "progress-text",
            paste0("Question ", pos, " of ", length(rv$order))),
        div(style = "background:#e9ecef;border-radius:10px;height:14px;overflow:hidden;margin-bottom:16px;",
            div(style = paste0("width:", pct_done,
                "%;height:100%;background:linear-gradient(90deg,#11998e,#38ef7d);"))),
        div(class = "topic-tag", q$topic),
        div(class = "qtext", q$q),
        radioButtons("choice", label = NULL, width = "100%",
                     choiceNames  = q$opts,
                     choiceValues = seq_along(q$opts),
                     selected = if (is.na(chosen)) character(0) else as.character(chosen)),
        br(),
        fluidRow(
          column(6, if (pos > 1) actionButton("prev_btn", "\u2039 Previous", class = "btn btn-nav")),
          column(6, align = "right",
            if (pos < length(rv$order))
              actionButton("next_btn", "Next \u203a", class = "btn btn-nav")
            else
              actionButton("submit_btn", "Submit & see marks", class = "btn btn-success")
          )
        )
      )

    } else {  # results
      passed <- rv$pct >= PASS_MARK

      banner <- if (passed)
        div(class = "banner-pass",
            h2(paste0("Congratulations, ", rv$name, "!")),
            p(paste0("You passed with ", rv$score, " / ", rv$total,
                     "  (", formatC(rv$pct, format = "f", digits = 1), "%)")))
      else
        div(class = "banner-fail",
            h2("Not passed yet"),
            p(paste0("You scored ", rv$score, " / ", rv$total,
                     "  (", formatC(rv$pct, format = "f", digits = 1), "%). ",
                     PASS_MARK, "% is required \u2014 do review and try again.")))

      cert_block <- if (passed)
        tagList(
          tags$hr(),
          h4("Your certificate", style = "text-align:center;color:#2d2d5a;"),
          HTML(cert_inner(rv$name, formatC(rv$pct, format = "f", digits = 1),
                          rv$issue_txt, rv$valid_txt)),
          br(),
          div(align = "center",
              downloadButton("dl_cert", "Download certificate (HTML)",
                             class = "btn btn-success"))
        )

      asked <- rv$order
      review <- lapply(seq_along(asked), function(i) {
        qid <- asked[i]; q <- question_bank[[qid]]; chosen <- rv$answers[qid]
        chosen_txt <- if (is.na(chosen)) "(not answered)" else q$opts[chosen]
        is_right <- !is.na(chosen) && chosen == q$correct
        div(class = "review-item",
          strong(paste0("Q", i, ". ", q$q)), br(),
          span(class = if (is_right) "review-correct" else "review-wrong",
               paste0("Your answer: ", chosen_txt, if (is_right) "  \u2713" else "  \u2717")),
          br(),
          if (!is_right) span(class = "review-correct",
                              paste0("Correct answer: ", q$opts[q$correct])),
          if (!is_right) br(),
          span(style = "color:#555;font-size:13px;", q$exp)
        )
      })

      tagList(
        banner,
        cert_block,
        tags$hr(),
        h4("Review", style = "text-align:center;color:#2d2d5a;"),
        review,
        br(),
        div(align = "center",
            actionButton("restart_btn", "Restart", class = "btn btn-primary"))
      )
    }
  })

  # ---- Start ----
  observeEvent(input$start_btn, {
    rv$name <- if (is.null(input$cand_name) || trimws(input$cand_name) == "")
      "Anonymous Candidate" else trimws(input$cand_name)
    rv$order   <- if (isTRUE(input$shuffle)) sample(seq_len(n_total)) else seq_len(n_total)
    rv$idx     <- 1
    rv$answers <- rep(NA_integer_, n_total)
    rv$stage   <- "quiz"
  })

  # ---- Save selection before navigating ----
  save_current <- function() {
    qid <- rv$order[rv$idx]; sel <- input$choice
    rv$answers[qid] <- if (is.null(sel) || length(sel) == 0) NA_integer_ else as.integer(sel)
  }

  observeEvent(input$next_btn, { save_current(); if (rv$idx < length(rv$order)) rv$idx <- rv$idx + 1 })
  observeEvent(input$prev_btn, { save_current(); if (rv$idx > 1) rv$idx <- rv$idx - 1 })

  observeEvent(input$submit_btn, {
    save_current()
    asked <- rv$order
    correct <- sum(vapply(asked, function(qid)
      !is.na(rv$answers[qid]) && rv$answers[qid] == question_bank[[qid]]$correct,
      logical(1)))
    rv$score <- correct
    rv$total <- length(asked)
    rv$pct   <- 100 * correct / length(asked)
    issue <- Sys.Date(); valid <- add_one_year(issue)
    rv$issue_txt <- format(issue, "%d %B %Y")
    rv$valid_txt <- format(valid, "%d %B %Y")
    rv$stage <- "results"
  })

  observeEvent(input$restart_btn, { rv$stage <- "start" })

  # ---- Certificate download ----
  output$dl_cert <- downloadHandler(
    filename = function()
      paste0("GSP_Certificate_", gsub("[^A-Za-z0-9]+", "_", rv$name), ".html"),
    content = function(file)
      writeLines(cert_full(rv$name, formatC(rv$pct, format = "f", digits = 1),
                           rv$issue_txt, rv$valid_txt), file)
  )
}

# -----------------------------------------------------------------------------
shinyApp(ui = ui, server = server)
