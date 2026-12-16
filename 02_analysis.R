# ============================================================
# 02_analysis.R  -  statistics, classification, explainability
# Output: outputs/results.rds  (loaded by the Shiny app)
# ============================================================
library(dplyr); library(tidyr); library(ranger)
set.seed(42)

df     <- readRDS("data/sample.rds")
counts <- readRDS("data/label_counts.rds")

meta <- c("label", "category", "malicious", "row_id")
num  <- names(df)[sapply(df, is.numeric)]
num  <- setdiff(num, meta)
num  <- num[sapply(df[num], function(x) sd(x) > 0)]       # drop constant columns
cat("Using", length(num), "numeric features\n")

slog <- function(x) sign(x) * log1p(abs(x))                # signed log for skewed data

# ---------- A. Descriptive statistics ----------
skew <- function(x) { m <- mean(x); s <- sd(x); mean((x - m)^3) / s^3 }
kurt <- function(x) { m <- mean(x); s <- sd(x); mean((x - m)^4) / s^4 - 3 }

desc <- tibble(
  feature = num,
  mean    = sapply(df[num], mean),
  median  = sapply(df[num], median),
  sd      = sapply(df[num], sd),
  skewness = sapply(df[num], skew),
  kurtosis = sapply(df[num], kurt)
)

# ---------- B. Kruskal-Wallis across attack categories ----------
ks <- df |> slice_sample(n = min(60000, nrow(df)))
kw <- bind_rows(lapply(num, function(f) {
  t <- kruskal.test(ks[[f]] ~ factor(ks$category))
  tibble(feature = f, H = unname(t$statistic), p_value = t$p.value,
         epsilon_sq = unname(t$statistic) / (nrow(ks) - 1))   # effect size
})) |>
  mutate(p_adj = p.adjust(p_value, "BH")) |>
  arrange(desc(epsilon_sq))

# ---------- C. Spearman correlation + redundant pairs ----------
cs  <- df |> slice_sample(n = min(20000, nrow(df)))
cor_mat <- cor(cs[num], method = "spearman", use = "pairwise.complete.obs")
red_pairs <- as.data.frame(as.table(cor_mat)) |>
  filter(as.character(Var1) < as.character(Var2), abs(Freq) >= 0.95) |>
  rename(feature_1 = Var1, feature_2 = Var2, spearman = Freq) |>
  arrange(desc(abs(spearman)))

# ---------- D. PCA ----------
pca_in <- scale(slog(as.matrix(cs[num])))
pca_in[is.na(pca_in)] <- 0
pca <- prcomp(pca_in)
pca_var <- summary(pca)$importance[2, 1:10]
pca_scores <- bind_cols(as_tibble(pca$x[, 1:3]),
                        cs |> select(label, category))
pca_load <- as_tibble(pca$rotation[, 1:3], rownames = "feature")

# ---------- E. Random Forest + metrics ----------
eval_model <- function(truth, pred) {
  lv   <- levels(truth)
  cm   <- table(Truth = truth, Pred = factor(pred, levels = lv))
  tp   <- diag(cm)
  rec  <- tp / rowSums(cm)
  prec <- tp / colSums(cm)
  f1   <- 2 * prec * rec / (prec + rec)
  list(cm = cm,
       per_class = tibble(class = lv, support = as.integer(rowSums(cm)),
                          precision = prec, recall = rec, f1 = f1),
       accuracy = sum(tp) / sum(cm),
       macro_f1 = mean(f1, na.rm = TRUE),
       balanced_accuracy = mean(rec, na.rm = TRUE))
}

# stratified 70/30 split
train <- df |> group_by(label) |> slice_sample(prop = 0.7) |> ungroup()
test  <- df |> filter(!row_id %in% train$row_id)

run_rf <- function(target, feats, trees = 200, importance = "none") {
  d <- train[c(target, feats)]; d[[target]] <- factor(d[[target]])
  fit <- ranger(dependent.variable.name = target, data = d, num.trees = trees,
                importance = importance, num.threads = parallel::detectCores() - 1,
                respect.unordered.factors = TRUE)
  pred <- predict(fit, test[feats])$predictions
  list(fit = fit, eval = eval_model(factor(test[[target]], levels = levels(d[[target]])), pred))
}

cat("Training fine-grained model (labels)...\n")
m_label <- run_rf("label",    num, importance = "permutation")
cat("Training category model...\n")
m_cat   <- run_rf("category", num, importance = "permutation")

imp <- function(m, name) tibble(feature = names(m$fit$variable.importance),
                                importance = m$fit$variable.importance, model = name)
importance_tbl <- bind_rows(imp(m_label, "label"), imp(m_cat, "category")) |>
  arrange(model, desc(importance))

# ---------- F. Most-confused attack pairs (Research 3) ----------
confused <- function(cm) {
  rs <- rowSums(cm)
  as.data.frame(cm, stringsAsFactors = FALSE) |>
    filter(Truth != Pred, Freq > 0) |>
    mutate(rate = Freq / rs[Truth]) |>
    arrange(desc(rate)) |> head(25)
}
confused_label <- confused(m_label$eval$cm)

# ---------- G. Feature reduction (Research 4) ----------
rank_feats <- importance_tbl |> filter(model == "label") |> pull(feature)
ks_seq <- unique(c(5, 10, 15, 20, length(rank_feats)))
ks_seq <- ks_seq[ks_seq <= length(rank_feats)]
reduction <- bind_rows(lapply(ks_seq, function(k) {
  cat("Feature-reduction model with top", k, "features\n")
  m <- run_rf("label", rank_feats[1:k], trees = 100)
  tibble(n_features = k, macro_f1 = m$eval$macro_f1,
         balanced_accuracy = m$eval$balanced_accuracy, accuracy = m$eval$accuracy)
}))

# ---------- H. Rare vs common attacks ----------
rare <- counts |>
  mutate(group = ifelse(n < quantile(n, 0.25), "Rare (bottom 25%)", "Other")) |>
  select(label, n, group)

# ---------- Save ----------
results <- list(
  features = num, desc = desc, kw = kw, cor = cor_mat, red_pairs = red_pairs,
  pca_var = pca_var, pca_scores = pca_scores, pca_load = pca_load,
  models = list(label = m_label$eval, category = m_cat$eval),
  importance = importance_tbl, confused = confused_label,
  reduction = reduction, rare = rare
)
saveRDS(results, "outputs/results.rds")

cat("\n==== SUMMARY ====\n")
cat(sprintf("Label model    : accuracy %.3f | macro-F1 %.3f | balanced acc %.3f\n",
            m_label$eval$accuracy, m_label$eval$macro_f1, m_label$eval$balanced_accuracy))
cat(sprintf("Category model : accuracy %.3f | macro-F1 %.3f | balanced acc %.3f\n",
            m_cat$eval$accuracy, m_cat$eval$macro_f1, m_cat$eval$balanced_accuracy))
print(reduction)
cat("Saved outputs/results.rds. Now run shiny::runApp()\n")
