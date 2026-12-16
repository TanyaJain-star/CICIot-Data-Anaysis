# ============================================================
# app.R  -  IoT Sentinel: CICIoT2023 analytics dashboard (dark SOC theme)
# Needs: www/style.css, outputs/results.rds, data/sample.rds, data/label_counts.rds
# Run:   shiny::runApp()
# ============================================================
library(shiny); library(bslib); library(dplyr); library(tidyr)
library(DT); library(plotly)

res    <- readRDS("outputs/results.rds")
dat    <- readRDS("data/sample.rds")
counts <- readRDS("data/label_counts.rds")
feats  <- res$features
slog   <- function(x) sign(x) * log1p(abs(x))
fmt    <- function(x) format(round(x), big.mark = ",", scientific = FALSE)

cat_pal <- c(Benign = "#10b981", DDoS = "#ef4444", DoS = "#f59e0b", Mirai = "#6d5ef0",
             Recon = "#22d3ee", Spoofing = "#ec4899", BruteForce = "#3b82f6", Web = "#a3e635")
heat_blue <- c("#0b0f17", "#134b8f", "#22d3ee")
heat_div  <- c("#2563eb", "#0f141c", "#ef4444")

# ---------- plotly dark helpers ----------
dark0 <- function(p) p |> layout(
  paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
  font = list(color = "#9fb0c3", family = "Inter"),
  legend = list(font = list(color = "#9fb0c3")),
  margin = list(l = 10, r = 10, t = 10, b = 10)) |> config(displayModeBar = FALSE)
dark <- function(p) p |> dark0() |> layout(
  xaxis = list(gridcolor = "#1f2a37", zerolinecolor = "#1f2a37"),
  yaxis = list(gridcolor = "#1f2a37", zerolinecolor = "#1f2a37"))

# ---------- UI helpers ----------
kpi <- function(title, value_id, sub_id, accent = "c-white")
  div(class = "kpi",
      div(class = "kpi-title", title),
      div(class = paste("kpi-value", accent), textOutput(value_id, inline = TRUE)),
      div(class = "kpi-sub", htmlOutput(sub_id, inline = TRUE)))

panel <- function(title, ..., tag = NULL, height = NULL)
  card(card_header(div(class = "panel-head", span(title), if (!is.null(tag)) span(class = "tag", tag))),
       ..., full_screen = FALSE)

status_pill <- function(r) ifelse(is.na(r) | r < 0.6, '<span class="status s-red">Weak</span>',
                           ifelse(r < 0.9, '<span class="status s-amber">Watch</span>',
                                           '<span class="status s-green">Reliable</span>'))
bar_html <- function(r) {
  r <- ifelse(is.na(r), 0, r)
  col <- ifelse(r < 0.6, "#ef4444", ifelse(r < 0.9, "#f59e0b", "#10b981"))
  sprintf('<div class="bar-wrap"><div class="bar"><div class="fill" style="width:%.0f%%;background:%s"></div></div><span>%.0f%%</span></div>',
          100 * r, col, 100 * r)
}

theme <- bs_theme(version = 5, bg = "#0b0f17", fg = "#e6edf3", primary = "#1f6feb",
                  secondary = "#6d5ef0", base_font = font_google("Inter"),
                  code_font = font_google("JetBrains Mono"))

ui <- page_navbar(
  title = tags$span(class = "brand", tags$span(class = "logo", "\U0001F6E1"), "IoT Sentinel"),
  window_title = "IoT Sentinel | CICIoT2023", theme = theme, fillable = FALSE,
  header = tags$head(tags$link(rel = "stylesheet", href = "style.css")),

  # ================= 1. COMMAND CENTER =================
  nav_panel("Command Center",
    layout_columns(fill = FALSE,
      kpi("Records in dataset", "v_total",  "s_total",  "c-white"),
      kpi("Attack labels",      "v_labels", "s_labels", "c-red"),
      kpi("Malicious traffic",  "v_mal",    "s_mal",    "c-amber"),
      kpi("Most frequent attack", "v_top",  "s_top",    "c-cyan")),
    layout_columns(col_widths = c(4, 5, 3), fill = FALSE, class = "mt-3",
      panel("Model Integrity", tag = "Random Forest",
        div(class = "mini-stats",
            div(div(class = "n c-cyan", textOutput("g_f1", inline = TRUE)), div(class = "l", "Macro-F1")),
            div(div(class = "n c-cyan", textOutput("g_acc", inline = TRUE)), div(class = "l", "Accuracy")),
            div(div(class = "n c-cyan", textOutput("g_ba", inline = TRUE)), div(class = "l", "Balanced acc."))),
        plotlyOutput("p_gauge", height = 190),
        uiOutput("kv_box")),
      panel("Feature Reduction Modeling", tag = "Research 4",
        plotlyOutput("p_red", height = 250),
        div(class = "insight", uiOutput("insight"))),
      panel("Attack Landscape",
        plotlyOutput("p_donut", height = 400))),
    div(class = "mt-3",
      panel("Attack Labels & Detection Status", tag = "Full-dataset counts · sample recall",
            DTOutput("t_status")))
  ),

  # ================= 2. ATTACK ANALYSIS =================
  nav_panel("Attack Analysis",
    layout_sidebar(
      sidebar = sidebar(
        checkboxGroupInput("a_cat", "Categories", sort(unique(counts$category)),
                           selected = sort(unique(counts$category))),
        checkboxInput("a_log", "Log scale (shows rare attacks)", TRUE)),
      panel("Attack frequency (full dataset)", plotlyOutput("p_attacks", height = 680)),
      div(class = "mt-3", panel("Rare attacks (bottom 25% by records)", DTOutput("t_rare"))))
  ),

  # ================= 3. STATISTICS =================
  nav_panel("Statistical Analysis",
    layout_sidebar(
      sidebar = sidebar(
        selectInput("s_feat", "Feature", feats, selected = feats[1]),
        selectInput("s_group", "Group by", c("category", "label")),
        checkboxInput("s_log", "Signed-log transform", TRUE)),
      layout_columns(col_widths = c(8, 4), fill = FALSE,
        panel("Distribution by group", plotlyOutput("p_box", height = 460)),
        panel("Descriptive stats", DTOutput("t_desc"))),
      div(class = "mt-3", panel("Kruskal-Wallis across categories (BH-adjusted p, effect size ε²)",
                                DTOutput("t_kw"))),
      div(class = "mt-3", panel("Spearman correlation", plotlyOutput("p_cor", height = 680))),
      div(class = "mt-3", panel("Redundant feature pairs (|rho| ≥ 0.95)", DTOutput("t_red"))))
  ),

  # ================= 4. EXPLAINABLE =================
  nav_panel("Explainable Analysis",
    layout_sidebar(
      sidebar = sidebar(
        radioButtons("e_model", "Model", c("Attack label (fine)" = "label", "Attack category" = "category")),
        sliderInput("e_n", "Top N features", 5, 30, 15)),
      layout_columns(col_widths = c(6, 6), fill = FALSE,
        panel("Permutation importance", tag = "OOB", plotlyOutput("p_imp", height = 500)),
        panel("Median value by category (z-scored)", plotlyOutput("p_prof", height = 500))),
      div(class = "mt-3",
        panel("PCA of network traffic",
          layout_columns(col_widths = c(8, 4), plotlyOutput("p_pca", height = 480), DTOutput("t_pcavar")))),
      div(class = "mt-3", div(class = "insight",
        "Importance shows which features the model relies on. It reflects statistical association, not causation."))
    )
  ),

  # ================= 5. PERFORMANCE =================
  nav_panel("Detection Performance",
    layout_sidebar(
      sidebar = sidebar(
        radioButtons("m_model", "Model", c("Attack label (fine)" = "label", "Attack category" = "category")),
        checkboxInput("m_norm", "Normalise confusion matrix by row", TRUE)),
      layout_columns(fill = FALSE,
        kpi("Accuracy", "m_acc", "m_acc_s", "c-cyan"),
        kpi("Macro-F1", "m_f1",  "m_f1_s",  "c-green"),
        kpi("Balanced accuracy", "m_ba", "m_ba_s", "c-purple")),
      div(class = "mt-3", panel("Confusion matrix (test set)", plotlyOutput("p_cm", height = 760))),
      layout_columns(col_widths = c(6, 6), fill = FALSE, class = "mt-3",
        panel("Per-class precision / recall / F1", DTOutput("t_pc")),
        panel("Recall vs class size (full dataset)", plotlyOutput("p_rare", height = 420))),
      div(class = "mt-3", panel("Most confused attack pairs (label model)", DTOutput("t_conf"))))
  ),

  # ================= 6. DATA EXPLORER =================
  nav_panel("Data Explorer",
    layout_sidebar(
      sidebar = sidebar(
        selectInput("d_cat", "Category", c("All", sort(unique(dat$category)))),
        uiOutput("d_label_ui"),
        selectizeInput("d_cols", "Columns", feats, selected = feats[1:8], multiple = TRUE),
        downloadButton("d_dl", "Download filtered CSV")),
      panel("Network records (stratified sample)", DTOutput("t_data")))
  ),

  nav_spacer(),
  nav_item(span(class = "pill-badge", HTML("CICIoT2023 · <b>offline analysis</b>")))
)

server <- function(input, output, session) {
  mal   <- counts |> filter(category != "Benign")
  mcat  <- res$models$category
  mlab  <- res$models$label

  # ---------- 1. Command Center ----------
  output$v_total  <- renderText(fmt(sum(counts$n)))
  output$s_total  <- renderUI(HTML(sprintf('<span class="info">%s rows in analysis sample</span>', fmt(nrow(dat)))))
  output$v_labels <- renderText(nrow(mal))
  output$s_labels <- renderUI(HTML(sprintf('<span class="info">across %d attack categories</span>', n_distinct(mal$category))))
  output$v_mal    <- renderText(sprintf("%.1f%%", 100 * sum(mal$n) / sum(counts$n)))
  output$s_mal    <- renderUI(HTML(sprintf('<span class="up">imbalance ratio %s : 1</span>', fmt(max(counts$n) / min(counts$n)))))
  top <- mal |> slice_max(n, n = 1)
  output$v_top    <- renderText(top$label)
  output$s_top    <- renderUI(HTML(sprintf('<span class="info">%s records</span>', fmt(top$n))))

  output$g_f1  <- renderText(sprintf("%.1f%%", 100 * mcat$macro_f1))
  output$g_acc <- renderText(sprintf("%.1f%%", 100 * mcat$accuracy))
  output$g_ba  <- renderText(sprintf("%.1f%%", 100 * mcat$balanced_accuracy))
  output$p_gauge <- renderPlotly({
    plot_ly(type = "indicator", mode = "gauge+number", value = round(100 * mcat$macro_f1, 1),
            number = list(suffix = "%", font = list(size = 40, color = "#e6edf3")),
            gauge = list(axis = list(range = list(0, 100), tickcolor = "#8b9bb0"),
                         bar = list(color = "#6d5ef0"), bgcolor = "#1f2a37", borderwidth = 0)) |>
      dark0() |> layout(margin = list(l = 25, r = 25, t = 25, b = 0))
  })
  output$kv_box <- renderUI({
    kv <- function(k, v) div(span(k), span(v))
    div(class = "kv",
        kv("Algorithm:", "Random Forest"), kv("Features:", length(feats)),
        kv("Classes:", n_distinct(dat$label)), kv("Sample rows:", fmt(nrow(dat))),
        kv("Split:", "70 / 30 strat."), kv("Gauge:", "category macro-F1"))
  })
  output$p_red <- renderPlotly({
    d <- res$reduction |> pivot_longer(-n_features, names_to = "metric")
    plot_ly(d, x = ~n_features, y = ~value, color = ~metric, type = "scatter", mode = "lines+markers",
            colors = c("#22d3ee", "#6d5ef0", "#f59e0b")) |>
      dark() |> layout(xaxis = list(title = "Top-N features"), yaxis = list(title = "Score"),
                       legend = list(orientation = "h", y = 1.18))
  })
  output$insight <- renderUI({
    pc   <- mlab$per_class |> filter(support > 0) |> arrange(recall)
    w    <- pc[1, ]; cf <- res$confused[1, ]
    topf <- res$importance |> filter(model == "label") |> slice_max(importance, n = 1) |> pull(feature)
    best <- res$reduction |> slice_max(macro_f1, n = 1, with_ties = FALSE)
    HTML(sprintf(paste0("<b>Auto-generated insight:</b> weakest class is <code>%s</code> (recall %.0f%%). ",
                        "Most frequent confusion: <code>%s</code> predicted as <code>%s</code> (%.0f%% of its records). ",
                        "Top feature: <code>%s</code>. Best macro-F1 (%.3f) used %d features."),
                 w$class, 100 * w$recall, cf$Truth, cf$Pred, 100 * cf$rate, topf, best$macro_f1, best$n_features))
  })
  output$p_donut <- renderPlotly({
    d <- counts |> group_by(category) |> summarise(n = sum(n))
    plot_ly(d, labels = ~category, values = ~n, type = "pie", hole = 0.62,
            marker = list(colors = unname(cat_pal[d$category]), line = list(color = "#0f141c", width = 2)),
            textinfo = "label") |> dark0() |> layout(showlegend = FALSE)
  })
  output$t_status <- renderDT({
    d <- counts |>
      left_join(mlab$per_class |> select(class, recall, f1), by = c("label" = "class")) |>
      arrange(recall) |>
      transmute(Category = category,
                `Attack label` = sprintf('<span class="mono">%s</span>', label),
                `Records (full dataset)` = n,
                `Detection recall` = bar_html(recall),
                Status = status_pill(recall),
                `F1` = round(f1, 3))
    datatable(d, escape = FALSE, rownames = FALSE, class = "hover",
              options = list(pageLength = 8, dom = "tp")) |> formatRound("Records (full dataset)", 0)
  })

  # ---------- 2. Attack analysis ----------
  output$p_attacks <- renderPlotly({
    d <- counts |> filter(category %in% input$a_cat) |> arrange(n)
    plot_ly(d, x = ~n, y = ~factor(label, label), color = ~category, colors = cat_pal,
            type = "bar", orientation = "h") |>
      dark() |> layout(xaxis = list(title = "Records", type = if (input$a_log) "log" else "linear"),
                       yaxis = list(title = ""))
  })
  output$t_rare <- renderDT({
    res$rare |> filter(group != "Other") |> arrange(n) |>
      datatable(options = list(pageLength = 10, dom = "tp"), rownames = FALSE, class = "hover") |>
      formatRound("n", 0)
  })

  # ---------- 3. Statistics ----------
  output$p_box <- renderPlotly({
    d <- dat |> select(grp = all_of(input$s_group), v = all_of(input$s_feat))
    if (input$s_log) d$v <- slog(d$v)
    plot_ly(d, x = ~v, y = ~grp, type = "box", color = ~grp, showlegend = FALSE) |>
      dark() |> layout(xaxis = list(title = input$s_feat), yaxis = list(title = ""))
  })
  output$t_desc <- renderDT({
    res$desc |> filter(feature == input$s_feat) |>
      pivot_longer(-feature, names_to = "statistic") |> select(-feature) |>
      datatable(options = list(dom = "t"), rownames = FALSE, class = "hover") |> formatSignif("value", 4)
  })
  output$t_kw <- renderDT({
    res$kw |> datatable(options = list(pageLength = 10, scrollX = TRUE, dom = "tp"),
                        rownames = FALSE, class = "hover") |>
      formatSignif(c("H", "p_value", "p_adj", "epsilon_sq"), 3)
  })
  output$p_cor <- renderPlotly({
    plot_ly(x = colnames(res$cor), y = rownames(res$cor), z = res$cor, type = "heatmap",
            colors = heat_div, zmin = -1, zmax = 1) |> dark0()
  })
  output$t_red <- renderDT(datatable(res$red_pairs, rownames = FALSE, class = "hover",
                                     options = list(pageLength = 8, dom = "tp")) |> formatRound("spearman", 3))

  # ---------- 4. Explainable ----------
  imp_sel <- reactive(res$importance |> filter(model == input$e_model) |> slice_max(importance, n = input$e_n))
  output$p_imp <- renderPlotly({
    d <- imp_sel() |> arrange(importance)
    plot_ly(d, x = ~importance, y = ~factor(feature, feature), type = "bar", orientation = "h",
            marker = list(color = "#22d3ee")) |>
      dark() |> layout(yaxis = list(title = ""), xaxis = list(title = "Permutation importance"))
  })
  output$p_prof <- renderPlotly({
    topf <- imp_sel()$feature
    d <- dat |> group_by(category) |> summarise(across(all_of(topf), median)) |>
      mutate(across(all_of(topf), ~ as.numeric(scale(.x)))) |>
      pivot_longer(-category, names_to = "feature", values_to = "z")
    plot_ly(d, x = ~category, y = ~factor(feature, rev(topf)), z = ~z, type = "heatmap", colors = heat_div) |>
      dark0() |> layout(yaxis = list(title = ""), xaxis = list(title = ""))
  })
  output$p_pca <- renderPlotly({
    plot_ly(res$pca_scores, x = ~PC1, y = ~PC2, color = ~category, colors = cat_pal, text = ~label,
            type = "scattergl", mode = "markers", marker = list(size = 4, opacity = 0.6)) |> dark()
  })
  output$t_pcavar <- renderDT({
    tibble(PC = paste0("PC", seq_along(res$pca_var)), variance_explained = res$pca_var) |>
      datatable(options = list(dom = "t", pageLength = 10), rownames = FALSE, class = "hover") |>
      formatPercentage("variance_explained", 1)
  })

  # ---------- 5. Performance ----------
  ev <- reactive(res$models[[input$m_model]])
  output$m_acc   <- renderText(sprintf("%.2f%%", 100 * ev()$accuracy))
  output$m_acc_s <- renderUI(HTML("<span>can hide weak minority classes</span>"))
  output$m_f1    <- renderText(sprintf("%.3f", ev()$macro_f1))
  output$m_f1_s  <- renderUI(HTML("<span>every class counts equally</span>"))
  output$m_ba    <- renderText(sprintf("%.3f", ev()$balanced_accuracy))
  output$m_ba_s  <- renderUI(HTML("<span>mean per-class recall</span>"))

  output$p_cm <- renderPlotly({
    cm <- ev()$cm
    m  <- if (input$m_norm) cm / pmax(rowSums(cm), 1) else cm
    plot_ly(x = colnames(m), y = rownames(m), z = unclass(m), type = "heatmap", colors = heat_blue) |>
      dark0() |> layout(xaxis = list(title = "Predicted"),
                        yaxis = list(title = "True", autorange = "reversed"),
                        margin = list(l = 140, b = 140))
  })
  output$t_pc <- renderDT({
    d <- ev()$per_class |> arrange(f1) |>
      transmute(Class = class, Support = support, Precision = round(precision, 3),
                Recall = bar_html(recall), F1 = round(f1, 3), Status = status_pill(recall))
    datatable(d, escape = FALSE, rownames = FALSE, class = "hover", options = list(pageLength = 10, dom = "tp"))
  })
  output$p_rare <- renderPlotly({
    d <- ev()$per_class
    d <- if (input$m_model == "label") left_join(d, counts, by = c("class" = "label"))
         else left_join(d, counts |> group_by(category) |> summarise(n = sum(n)), by = c("class" = "category"))
    plot_ly(d, x = ~n, y = ~recall, text = ~class, type = "scatter", mode = "markers",
            marker = list(size = 11, color = "#6d5ef0", line = list(color = "#a79dff", width = 1))) |>
      dark() |> layout(xaxis = list(title = "Records in full dataset (log)", type = "log"),
                       yaxis = list(title = "Recall", range = c(0, 1.05)))
  })
  output$t_conf <- renderDT({
    res$confused |> rename(true_label = Truth, predicted_as = Pred, count = Freq) |>
      datatable(rownames = FALSE, class = "hover", options = list(pageLength = 8, dom = "tp")) |>
      formatPercentage("rate", 1)
  })

  # ---------- 6. Explorer ----------
  output$d_label_ui <- renderUI({
    labs <- if (input$d_cat == "All") unique(dat$label) else unique(dat$label[dat$category == input$d_cat])
    selectInput("d_label", "Label", c("All", sort(labs)))
  })
  filt <- reactive({
    d <- dat
    if (input$d_cat != "All") d <- d |> filter(category == input$d_cat)
    if (!is.null(input$d_label) && input$d_label != "All") d <- d |> filter(label == input$d_label)
    d |> select(label, category, all_of(input$d_cols))
  })
  output$t_data <- renderDT(datatable(filt(), filter = "top", rownames = FALSE, class = "hover",
                                      options = list(pageLength = 15, scrollX = TRUE)))
  output$d_dl <- downloadHandler(filename = function() "filtered_traffic.csv",
                                 content  = function(f) write.csv(filt(), f, row.names = FALSE))
}

shinyApp(ui, server)
