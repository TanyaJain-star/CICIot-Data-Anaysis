# =============================================================================
# comparison_page.R  -  "Model Comparison" page for the IoT Sentinel dashboard
# Provides: comparison_ui()  and  comparison_server(input, output, session)
# Needs   : outputs/model_comparison.rds  (created by 03_model_comparison.R)
# All input/output ids start with "mc_" so they cannot clash with your other pages.
# =============================================================================
suppressPackageStartupMessages({
  library(shiny); library(bslib); library(plotly); library(DT); library(dplyr); library(tidyr)
})

MC_PATH <- "outputs/model_comparison.rds"
MC <- if (file.exists(MC_PATH)) readRDS(MC_PATH) else NULL

mc_palette <- c("Random Forest" = "#38bdf8", "AdaBoost" = "#f59e0b",
                "Bayesian Network (TAN)" = "#a78bfa", "Naive Bayes (baseline)" = "#34d399")
mc_colors <- function(models) {
  cols <- mc_palette[models]
  cols[is.na(cols)] <- c("#f472b6", "#fb7185", "#94a3b8")[seq_len(sum(is.na(cols)))]
  setNames(unname(cols), models)
}

mc_metric_choices <- c(
  "Macro-F1" = "macro_f1", "Accuracy" = "accuracy", "Balanced accuracy" = "balanced_accuracy",
  "Rare-class macro-F1" = "rare_macro_f1", "Weighted F1" = "weighted_f1",
  "Cohen's kappa" = "kappa", "Category macro-F1 (8 classes)" = "category_macro_f1",
  "Category accuracy (8 classes)" = "category_accuracy")

mc_css <- "
.mc-page { --mc-panel: var(--panel, #131a26); --mc-border: rgba(148,163,184,.18); color:#e2e8f0; }
.mc-head h2 { font-weight:700; margin-bottom:.15rem; }
.mc-head p  { color:#94a3b8; max-width:900px; }
.mc-kpis { display:grid; grid-template-columns:repeat(auto-fit,minmax(210px,1fr)); gap:14px; margin:14px 0; }
.mc-kpi { background:var(--mc-panel); border:1px solid var(--mc-border); border-radius:12px; padding:14px 16px; }
.mc-kpi-t { font-size:.72rem; letter-spacing:.08em; text-transform:uppercase; color:#94a3b8; }
.mc-kpi-v { font-size:1.5rem; font-weight:700; margin:.1rem 0; }
.mc-kpi-s { font-size:.82rem; color:#94a3b8; }
.mc-insight { background:linear-gradient(135deg,rgba(56,189,248,.10),rgba(167,139,250,.10));
  border:1px solid var(--mc-border); border-left:4px solid #38bdf8; border-radius:12px;
  padding:14px 18px; margin:6px 0 14px; line-height:1.55; }
.mc-insight b.t { color:#38bdf8; letter-spacing:.06em; font-size:.75rem; text-transform:uppercase; }
.mc-page .card { background:var(--mc-panel); border:1px solid var(--mc-border); color:#e2e8f0; margin-bottom:14px; }
.mc-page .card-header { background:transparent; border-bottom:1px solid var(--mc-border); font-weight:600; }
.mc-note { color:#94a3b8; font-size:.85rem; }
.mc-page table.dataTable, .mc-page table.dataTable td, .mc-page table.dataTable th,
.mc-page .dataTables_wrapper, .mc-page .dataTables_info, .mc-page .dataTables_length,
.mc-page .dataTables_filter { color:#e2e8f0 !important; background:transparent !important; }
.mc-page table.dataTable tbody tr:hover { background:rgba(148,163,184,.10) !important; }
.mc-page .dataTables_wrapper input, .mc-page .dataTables_wrapper select {
  background:#0b1220; color:#e2e8f0; border:1px solid var(--mc-border); border-radius:6px; }
.mc-page .paginate_button { color:#e2e8f0 !important; }
"

mc_dark <- function(p, xtitle = "", ytitle = "", ...) {
  grid <- "rgba(148,163,184,.15)"
  layout(p, paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
         font = list(color = "#cbd5e1"),
         xaxis = list(title = xtitle, gridcolor = grid, zeroline = FALSE),
         yaxis = list(title = ytitle, gridcolor = grid, zeroline = FALSE),
         legend = list(orientation = "h", y = -0.25), ...) |>
    config(displaylogo = FALSE)
}

mc_kpi <- function(title, value, sub, color) {
  div(class = "mc-kpi", style = paste0("border-top:3px solid ", color, ";"),
      div(class = "mc-kpi-t", title), div(class = "mc-kpi-v", value), div(class = "mc-kpi-s", sub))
}

# ---------------------------------------------------------------- UI ----------
comparison_ui <- function() {
  if (is.null(MC)) {
    return(nav_panel(
      title = "Model Comparison", value = "model_comparison",
      card(card_header("Model comparison results not found"),
           p("Run ", code("source(\"03_model_comparison.R\")"),
             " first, then restart the app. The script creates ",
             code("outputs/model_comparison.rds"), "."))))
  }
  models <- MC$summary$model
  nav_panel(
    title = "Model Comparison", value = "model_comparison",
    div(class = "mc-page", tags$style(HTML(mc_css)),
        div(class = "mc-head",
            h2("Model Comparison"),
            p("Random Forest, AdaBoost and a Bayesian Network classifier trained and tested on the ",
              "same stratified split, so every difference you see comes from the model, not the data. ",
              "Metrics weight every attack class equally, so rare attacks are not hidden by accuracy.")),
        uiOutput("mc_kpis"),
        uiOutput("mc_insight"),
        layout_columns(
          col_widths = c(7, 5),
          card(card_header("Overall metrics (held-out test set)"), DTOutput("mc_table")),
          card(card_header("Compare a metric"),
               selectInput("mc_metric", NULL, choices = mc_metric_choices, selected = "macro_f1"),
               plotlyOutput("mc_bar", height = "330px"))),
        card(card_header("Per-attack F1 by model (weakest classes on top)"),
             p(class = "mc-note", "Green = detected well, red = missed. Rare attacks are marked with * ."),
             plotlyOutput("mc_heat", height = "860px")),
        layout_columns(
          col_widths = c(6, 6),
          card(card_header("Confusion matrix (row-normalised)"),
               layout_columns(col_widths = c(6, 6),
                              selectInput("mc_cm_model", "Model", choices = models),
                              selectInput("mc_cm_level", "Level",
                                          choices = c("34 attack labels" = "label",
                                                      "8 categories" = "category"))),
               plotlyOutput("mc_cm", height = "560px")),
          card(card_header("Does class size decide recall?"),
               p(class = "mc-note", "Each dot is one attack label. Left = rare, right = common."),
               plotlyOutput("mc_rare", height = "560px"))),
        layout_columns(
          col_widths = c(6, 6),
          card(card_header("Accuracy vs training cost"), plotlyOutput("mc_eff", height = "360px")),
          card(card_header("Is the difference real? (McNemar test)"),
               p(class = "mc-note", "Paired test on the same test rows. p < 0.05 means the two models ",
                 "do not make errors at the same rate."),
               DTOutput("mc_mcnemar"))),
        card(card_header("Which features do the ensembles rely on?"),
             layout_columns(col_widths = c(4, 8),
                            sliderInput("mc_topn", "Top N features", min = 5, max = 25, value = 12, step = 1),
                            p(class = "mc-note",
                              "Importance is rescaled to % of each model's total so the two can be compared. ",
                              "Random Forest uses impurity importance and AdaBoost uses its boosted-tree importance; ",
                              "both show association, not causation.")),
             plotlyOutput("mc_imp", height = "460px")),
        card(card_header("Bayesian network: learned feature dependencies"),
             p(class = "mc-note",
               "The Tree-Augmented Naive Bayes structure links each feature to the attack label and to ",
               "at most one other feature. These are the feature-to-feature links it found."),
             DTOutput("mc_arcs"))))
}

# ------------------------------------------------------------- server --------
comparison_server <- function(input, output, session) {
  if (is.null(MC)) return(invisible(NULL))
  S   <- MC$summary
  PC  <- MC$per_class
  col <- mc_colors(S$model)
  cfg <- MC$config

  output$mc_kpis <- renderUI({
    best_f1   <- S[which.max(S$macro_f1), ]
    best_rare <- S[which.max(S$rare_macro_f1), ]
    fastest   <- S[which.min(S$train_seconds), ]
    div(class = "mc-kpis",
        mc_kpi("Best macro-F1", sprintf("%.3f", best_f1$macro_f1), best_f1$model, "#38bdf8"),
        mc_kpi("Best on rare attacks", sprintf("%.3f", best_rare$rare_macro_f1),
               paste0(best_rare$model, " (", length(MC$rare_labels), " rare labels)"), "#f59e0b"),
        mc_kpi("Fastest to train", sprintf("%.0f s", fastest$train_seconds), fastest$model, "#34d399"),
        mc_kpi("Test set", format(cfg$n_test, big.mark = ","),
               paste(cfg$n_features, "features, same split for all models"), "#a78bfa"))
  })

  output$mc_insight <- renderUI({
    b   <- S[which.max(S$macro_f1), ]
    gap <- S |> mutate(gap = accuracy - macro_f1) |> slice_max(gap, n = 1, with_ties = FALSE)
    worst <- PC |> group_by(label) |> summarise(f1 = mean(f1), .groups = "drop") |>
      slice_min(f1, n = 1, with_ties = FALSE)
    div(class = "mc-insight",
        tags$b(class = "t", "Auto-generated insight"), br(),
        sprintf(paste0("%s has the highest macro-F1 (%.3f). The widest gap between accuracy and macro-F1 ",
                       "is for %s (%.3f vs %.3f), which means its overall accuracy hides weak classes. ",
                       "Averaged over all models, the hardest attack to detect is %s (mean F1 %.2f)."),
                b$model, b$macro_f1, gap$model, gap$accuracy, gap$macro_f1, worst$label, worst$f1))
  })

  output$mc_table <- renderDT({
    d <- S |> transmute(
      Model = model, Accuracy = accuracy, `Balanced acc.` = balanced_accuracy,
      `Macro-F1` = macro_f1, `Rare macro-F1` = rare_macro_f1, Kappa = kappa,
      `Log loss` = log_loss, `Train (s)` = train_seconds, `Predict (s)` = predict_seconds)
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 10, scrollX = TRUE)) |>
      formatRound(2:7, 3) |> formatRound(8:9, 1) |>
      formatStyle("Macro-F1", background = styleColorBar(c(0, 1), "rgba(56,189,248,.45)"),
                  backgroundSize = "100% 70%", backgroundRepeat = "no-repeat",
                  backgroundPosition = "center")
  })

  output$mc_bar <- renderPlotly({
    m <- input$mc_metric
    d <- S |> transmute(model, value = .data[[m]])
    plot_ly(d, x = ~model, y = ~value, color = ~model, colors = col, type = "bar",
            text = ~sprintf("%.3f", value), textposition = "outside",
            hovertemplate = "%{x}<br>%{y:.4f}<extra></extra>") |>
      mc_dark(ytitle = names(mc_metric_choices)[mc_metric_choices == m], showlegend = FALSE,
              margin = list(t = 20)) |>
      layout(yaxis = list(range = c(0, min(1.05, max(d$value, na.rm = TRUE) * 1.15 + 0.02)),
                          gridcolor = "rgba(148,163,184,.15)"))
  })

  output$mc_heat <- renderPlotly({
    w <- PC |> mutate(lab = ifelse(rare, paste0(label, " *"), label)) |>
      select(lab, model, f1) |> pivot_wider(names_from = model, values_from = f1)
    ord <- order(rowMeans(as.matrix(w[, S$model]), na.rm = TRUE))
    w <- w[ord, ]
    z <- as.matrix(w[, S$model])
    plot_ly(x = S$model, y = factor(w$lab, levels = w$lab), z = z, type = "heatmap",
            zmin = 0, zmax = 1, colorscale = list(c(0, "#7f1d1d"), c(0.5, "#facc15"), c(1, "#16a34a")),
            text = round(z, 2), texttemplate = "%{text}",
            hovertemplate = "%{y}<br>%{x}<br>F1 %{z:.3f}<extra></extra>",
            colorbar = list(title = "F1")) |>
      mc_dark(margin = list(l = 190)) |>
      layout(xaxis = list(side = "top"), yaxis = list(automargin = TRUE))
  })

  output$mc_cm <- renderPlotly({
    req(input$mc_cm_model, input$mc_cm_level)
    cm <- if (input$mc_cm_level == "label") MC$confusion[[input$mc_cm_model]]
          else MC$confusion_category[[input$mc_cm_model]]
    pct <- sweep(cm, 1, pmax(rowSums(cm), 1), "/") * 100
    plot_ly(x = colnames(cm), y = rownames(cm), z = pct, type = "heatmap",
            colorscale = list(c(0, "#0b1220"), c(1, "#38bdf8")), zmin = 0, zmax = 100,
            hovertemplate = "True: %{y}<br>Predicted: %{x}<br>%{z:.1f}% of true class<extra></extra>",
            colorbar = list(title = "% of row")) |>
      mc_dark(xtitle = "Predicted", ytitle = "True", margin = list(l = 120, b = 120)) |>
      layout(yaxis = list(autorange = "reversed", automargin = TRUE, title = "True",
                          gridcolor = "rgba(0,0,0,0)"),
             xaxis = list(tickangle = -60, title = "Predicted", gridcolor = "rgba(0,0,0,0)"))
  })

  output$mc_rare <- renderPlotly({
    plot_ly(PC, x = ~support, y = ~recall, color = ~model, colors = col,
            type = "scatter", mode = "markers", marker = list(size = 9, opacity = .8),
            text = ~label, hovertemplate = "%{text}<br>test rows %{x}<br>recall %{y:.2f}<extra></extra>") |>
      mc_dark(xtitle = "Test rows for this label (log scale)", ytitle = "Recall") |>
      layout(xaxis = list(type = "log", title = "Test rows for this label (log scale)",
                          gridcolor = "rgba(148,163,184,.15)"),
             yaxis = list(range = c(-0.02, 1.05), title = "Recall", gridcolor = "rgba(148,163,184,.15)"))
  })

  output$mc_eff <- renderPlotly({
    plot_ly(S, x = ~train_seconds, y = ~macro_f1, color = ~model, colors = col,
            type = "scatter", mode = "markers+text", text = ~model, textposition = "top center",
            marker = list(size = 16), showlegend = FALSE,
            hovertemplate = "%{text}<br>train %{x:.0f}s<br>macro-F1 %{y:.3f}<extra></extra>") |>
      mc_dark(xtitle = "Training time in seconds (log scale)", ytitle = "Macro-F1",
              margin = list(t = 20)) |>
      layout(xaxis = list(type = "log", title = "Training time in seconds (log scale)",
                          gridcolor = "rgba(148,163,184,.15)"),
             yaxis = list(range = c(0, 1.05), title = "Macro-F1", gridcolor = "rgba(148,163,184,.15)"))
  })

  output$mc_mcnemar <- renderDT({
    req(!is.null(MC$mcnemar))
    d <- MC$mcnemar |> transmute(
      `Model A` = model_a, `Model B` = model_b, `Only A correct` = only_a_correct,
      `Only B correct` = only_b_correct, `p-value` = p_value, Verdict = verdict)
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 10, scrollX = TRUE)) |>
      formatSignif("p-value", 3)
  })

  output$mc_imp <- renderPlotly({
    imp <- MC$importance |> group_by(model) |>
      mutate(pct = importance / sum(importance) * 100) |> ungroup()
    top <- imp |> group_by(feature) |> summarise(m = mean(pct), .groups = "drop") |>
      slice_max(m, n = input$mc_topn, with_ties = FALSE)
    d <- imp |> filter(feature %in% top$feature) |>
      mutate(feature = factor(feature, levels = rev(top$feature[order(-top$m)])))
    plot_ly(d, x = ~pct, y = ~feature, color = ~model, colors = col, type = "bar",
            orientation = "h",
            hovertemplate = "%{y}<br>%{x:.1f}% of total importance<extra></extra>") |>
      mc_dark(xtitle = "Share of total importance (%)", margin = list(l = 130)) |>
      layout(barmode = "group", yaxis = list(automargin = TRUE, title = ""))
  })

  output$mc_arcs <- renderDT({
    req(nrow(MC$bn_arcs) > 0)
    d <- MC$bn_arcs |> transmute(`Parent feature` = from, `Child feature` = to)
    datatable(d, rownames = FALSE, options = list(pageLength = 8, dom = "tip"))
  })
}
