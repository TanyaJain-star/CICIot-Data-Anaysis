
# ============================================================
# 01_prepare_data.R  -  CICIoT2023: load, clean, sample
# Put ALL downloaded CSV files in:  data/raw/
# Run from the project root folder (open the folder as an RStudio Project)
# ============================================================

pkgs <- c("duckdb", "DBI", "dplyr", "tidyr", "janitor", "ggplot2", "ranger",
          "shiny", "bslib", "DT", "plotly")
new <- setdiff(pkgs, rownames(installed.packages()))
if (length(new)) install.packages(new)

library(duckdb); library(DBI); library(dplyr); library(janitor)

dir.create("data",    showWarnings = FALSE)
dir.create("outputs", showWarnings = FALSE)

CAP_PER_CLASS <- 10000   # max rows kept per attack label (raise if your PC allows)
set.seed(42)

# ---- 1. Point DuckDB at the CSV files (no need to load 46M rows in R) ----
csv_glob <- normalizePath("data/raw", winslash = "/", mustWork = TRUE)
csv_glob <- paste0(csv_glob, "/**/*.csv")

con <- dbConnect(duckdb())
dbExecute(con, sprintf(
  "CREATE VIEW raw AS SELECT * FROM read_csv_auto('%s', union_by_name = true, ignore_errors = true)",
  csv_glob))

cols <- dbListFields(con, "raw")
cat("Columns found:", length(cols), "\n"); print(cols)

lab <- cols[tolower(cols) == "label"]
if (length(lab) != 1) stop("Could not find a 'label' column. Check names printed above and edit `lab` manually.")

# ---- 2. TRUE class distribution (full dataset) - used for imbalance analysis ----
counts <- dbGetQuery(con, sprintf(
  'SELECT "%s" AS label, COUNT(*) AS n FROM raw GROUP BY 1 ORDER BY n DESC', lab))
counts$n <- as.numeric(counts$n)

map_category <- function(x) {
  case_when(
    grepl("^benign",            x, ignore.case = TRUE) ~ "Benign",
    grepl("^ddos",              x, ignore.case = TRUE) ~ "DDoS",
    grepl("^dos",               x, ignore.case = TRUE) ~ "DoS",
    grepl("^mirai",             x, ignore.case = TRUE) ~ "Mirai",
    grepl("^recon|^vulnerab",   x, ignore.case = TRUE) ~ "Recon",
    grepl("spoof|mitm",         x, ignore.case = TRUE) ~ "Spoofing",
    grepl("brute|dictionary",   x, ignore.case = TRUE) ~ "BruteForce",
    TRUE                                                ~ "Web"
  )
}
counts$category <- map_category(counts$label)
saveRDS(counts, "data/label_counts.rds")
print(counts)

# ---- 3. Stratified sample in ONE pass over the files ----
fr <- counts |> transmute(label, frac = pmin(1, CAP_PER_CLASS * 1.3 / n))
dbWriteTable(con, "fr", fr, overwrite = TRUE)

sample_df <- dbGetQuery(con, sprintf(
  'SELECT * EXCLUDE (rnd, frac) FROM (
     SELECT r.*, f.frac, random() AS rnd
     FROM raw r JOIN fr f ON r."%s" = f.label
   ) WHERE rnd < frac', lab))
dbDisconnect(con, shutdown = TRUE)

# ---- 4. Clean ----
df <- sample_df |>
  janitor::clean_names() |>
  rename(label = tolower(lab)) |>
  mutate(across(where(is.numeric), ~ ifelse(is.finite(.x), .x, NA_real_)))

cat("Rows before cleaning:", nrow(df), "\n")
cat("Missing values:", sum(is.na(df)), "\n")
cat("Duplicate rows:", sum(duplicated(df)), "\n")

df <- df |>
  distinct() |>
  tidyr::drop_na() |>
  group_by(label) |>
  slice_sample(n = CAP_PER_CLASS) |>      # cap (keeps rare classes whole)
  ungroup() |>
  mutate(category = map_category(label),
         malicious = ifelse(category == "Benign", "Benign", "Malicious"),
         row_id = row_number())

cat("Final sample:", nrow(df), "rows\n")
print(table(df$label))
saveRDS(df, "data/sample.rds")
cat("Saved data/sample.rds and data/label_counts.rds. Now run 02_analysis.R\n")

