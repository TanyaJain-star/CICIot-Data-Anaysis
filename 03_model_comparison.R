# =============================================================================
# 03_model_comparison.R
# Compare Random Forest, AdaBoost and a Bayesian Network classifier on the SAME
# stratified train/test split of the CICIoT2023 sample.
#
# Input : data/sample.rds              (created by 01_prepare_data.R)
# Output: outputs/model_comparison.rds (read by the dashboard)
#         outputs/model_comparison_summary.csv
#
# Run   : setwd("/Users/tanya/Documents/R_project"); source("03_model_comparison.R")
# =============================================================================

# ---- 0. Settings (change these if the run is too slow) ----------------------
SEED            <- 2023
TRAIN_FRAC      <- 0.70
RF_TREES        <- 200
ADA_ITER        <- 50      # boosting rounds
ADA_DEPTH       <- 6       # depth of each weak tree
ADA_TRAIN_CAP   <- 2000    # max training rows per label for AdaBoost (use Inf for all rows)
BN_BINS         <- 5       # quantile bins used to discretise features for the Bayesian network
BN_ISS          <- 1       # Bayesian smoothing (imaginary sample size)
RUN_NAIVE_BAYES <- TRUE    # also fit plain Naive Bayes as a simple baseline
RARE_THRESHOLD  <- 2000    # labels with fewer sample rows than this count as "rare"

# ---- 1. Packages -------------------------------------------------------------
pkgs <- c("dplyr", "tibble", "ranger", "adabag", "rpart", "bnlearn")
missing_pkgs <- setdiff(pkgs, rownames(installed.packages()))
if (length(missing_pkgs)) install.packages(missing_pkgs)
suppressPackageStartupMessages(invisible(lapply(pkgs, library, character.only = TRUE)))

dir.create("outputs", showWarnings = FALSE)
N_THREADS <- max(1, parallel::detectCores() - 1)
t_start   <- Sys.time()

# ---- 2. Load data ------------------------------------------------------------
df <- readRDS("data/sample.rds")
if (!"label" %in% names(df)) stop("sample.rds has no 'label' column.")

map_category <- function(l) {
  dplyr::case_when(
    grepl("^Benign", l)                                 ~ "Benign",
    grepl("^DDoS", l)                                   ~ "DDoS",
    grepl("^DoS", l)                                    ~ "DoS",
    grepl("^Mirai", l)                                  ~ "Mirai",
    grepl("^Recon|VulnerabilityScan", l)                ~ "Recon",
    grepl("Spoofing", l)                                ~ "Spoofing",
    grepl("BruteForce", l)                              ~ "BruteForce",
    TRUE                                                ~ "Web"
  )
}
if (!"category" %in% names(df)) df$category <- map_category(as.character(df$label))

label_chr <- as.character(df$label)
feats <- names(df)[vapply(df, is.numeric, logical(1))]
feats <- feats[vapply(feats, function(f) length(unique(df[[f]])) > 1, logical(1))]
message("Using ", length(feats), " numeric features and ", length(unique(label_chr)), " labels")

# Model-safe column names (the dataset has names with spaces); keep a map to display names
safe <- make.names(feats, unique = TRUE)
feat_map <- setNames(feats, safe)

dat <- as.data.frame(df[, feats, drop = FALSE])
names(dat) <- safe
dat$label <- factor(label_chr)
lv <- levels(dat$label)
cat_of <- setNames(df$category[match(lv, label_chr)], lv)
cat_lv <- sort(unique(unname(cat_of)))

# ---- 3. ONE stratified split shared by every model ---------------------------
set.seed(SEED)
dat$.row <- seq_len(nrow(dat))
train_idx <- dat |>
  group_by(label) |>
  slice_sample(prop = TRAIN_FRAC) |>
  pull(.row)
dat$.row <- NULL
train <- dat[train_idx, ]
test  <- dat[-train_idx, ]
message("Train rows: ", nrow(train), " | Test rows: ", nrow(test))

sample_counts <- table(dat$label)
rare_labels   <- names(sample_counts)[sample_counts < RARE_THRESHOLD]

# ---- 4. Metric helpers -------------------------------------------------------
cls_metrics <- function(truth, pred, levs) {
  truth <- factor(truth, levels = levs)
  pred  <- factor(pred,  levels = levs)
  cm <- table(truth, pred)
  n  <- sum(cm)
  tp <- as.numeric(diag(cm))
  fp <- as.numeric(colSums(cm)) - tp
  fn <- as.numeric(rowSums(cm)) - tp
  support   <- as.numeric(rowSums(cm))
  precision <- ifelse(tp + fp == 0, 0, tp / (tp + fp))
  recall    <- ifelse(tp + fn == 0, 0, tp / (tp + fn))
  f1        <- ifelse(precision + recall == 0, 0, 2 * precision * recall / (precision + recall))
  po <- sum(tp) / n
  pe <- sum(as.numeric(rowSums(cm)) * as.numeric(colSums(cm))) / n^2
  list(
    cm = matrix(as.integer(cm), nrow = length(levs), dimnames = list(truth = levs, pred = levs)),
    per_class = tibble(label = levs, support = as.integer(support),
                       precision = precision, recall = recall, f1 = f1),
    accuracy = po, macro_f1 = mean(f1), macro_precision = mean(precision),
    balanced_acc = mean(recall), weighted_f1 = sum(f1 * support) / n,
    kappa = (po - pe) / (1 - pe)
  )
}

log_loss <- function(truth, prob, levs) {
  idx <- cbind(seq_along(truth), match(as.character(truth), levs))
  -mean(log(pmax(prob[idx], 1e-15)))
}

results <- list()   # one entry per model

evaluate_model <- function(name, prob, train_sec, pred_sec, n_train) {
  prob <- prob[, lv, drop = FALSE]
  pred <- factor(lv[max.col(prob, ties.method = "first")], levels = lv)
  m_lab <- cls_metrics(test$label, pred, lv)
  m_cat <- cls_metrics(cat_of[as.character(test$label)], cat_of[as.character(pred)], cat_lv)
  pc <- m_lab$per_class
  rare_f1 <- mean(pc$f1[pc$label %in% rare_labels])
  results[[name]] <<- list(
    summary = tibble(
      model = name,
      accuracy = m_lab$accuracy, balanced_accuracy = m_lab$balanced_acc,
      macro_precision = m_lab$macro_precision, macro_f1 = m_lab$macro_f1,
      weighted_f1 = m_lab$weighted_f1, kappa = m_lab$kappa,
      log_loss = log_loss(test$label, prob, lv),
      rare_macro_f1 = rare_f1,
      category_accuracy = m_cat$accuracy, category_macro_f1 = m_cat$macro_f1,
      train_seconds = train_sec, predict_seconds = pred_sec, n_train = n_train
    ),
    per_class = pc |> mutate(model = name, category = unname(cat_of[label]),
                             rare = label %in% rare_labels),
    cm = m_lab$cm, cm_category = m_cat$cm,
    correct = as.character(pred) == as.character(test$label)
  )
  message(sprintf("  %-26s acc %.3f | macro-F1 %.3f | rare macro-F1 %.3f | train %.0fs",
                  name, m_lab$accuracy, m_lab$macro_f1, rare_f1, train_sec))
}

# ---- 5. Model 1: Random Forest ----------------------------------------------
message("\n[1/3] Random Forest ...")
t0 <- Sys.time()
rf <- ranger(label ~ ., data = train, num.trees = RF_TREES, probability = TRUE,
             importance = "impurity", num.threads = N_THREADS, seed = SEED)
rf_train_sec <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
t0 <- Sys.time()
rf_prob <- predict(rf, test, num.threads = N_THREADS)$predictions
rf_pred_sec <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
evaluate_model("Random Forest", rf_prob, rf_train_sec, rf_pred_sec, nrow(train))
rf_imp <- tibble(feature = unname(feat_map[names(rf$variable.importance)]),
                 importance = as.numeric(rf$variable.importance), model = "Random Forest")
rm(rf); invisible(gc())

# ---- 6. Model 2: AdaBoost (SAMME multi-class, rpart weak learners) -----------
message("\n[2/3] AdaBoost (", ADA_ITER, " rounds, depth ", ADA_DEPTH, ") - this is the slowest step ...")
ada_train <- train
if (is.finite(ADA_TRAIN_CAP)) {
  set.seed(SEED)
  ada_train <- train |> group_by(label) |> slice_sample(n = ADA_TRAIN_CAP) |> ungroup()
}
ada_train <- as.data.frame(ada_train)
message("  AdaBoost training rows: ", nrow(ada_train))
set.seed(SEED)
t0 <- Sys.time()
ada <- boosting(label ~ ., data = ada_train, boos = TRUE, mfinal = ADA_ITER,
                coeflearn = "Breiman",
                control = rpart.control(maxdepth = ADA_DEPTH, cp = 0.001, minsplit = 10))
ada_train_sec <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
t0 <- Sys.time()
ada_out <- predict(ada, newdata = test)
ada_pred_sec <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
ada_prob <- ada_out$prob
colnames(ada_prob) <- levels(ada_train$label)
evaluate_model("AdaBoost", ada_prob, ada_train_sec, ada_pred_sec, nrow(ada_train))
ada_imp <- tibble(feature = unname(feat_map[names(ada$imp)]),
                  importance = as.numeric(ada$imp), model = "AdaBoost")
rm(ada, ada_out, ada_train); invisible(gc())

# ---- 7. Model 3: Bayesian Network classifier (TAN) ---------------------------
# Bayesian networks need discrete variables, so each feature is cut into quantile
# bins learned on the TRAINING data only, then applied to the test data.
message("\n[3/3] Bayesian Network (discretise -> learn structure -> fit -> predict) ...")
fit_breaks <- function(x, bins) {
  u <- sort(unique(x))
  if (length(u) < 2) return(NULL)
  inner <- if (length(u) <= bins) {
    (head(u, -1) + tail(u, -1)) / 2
  } else {
    unique(quantile(x, probs = seq(0, 1, length.out = bins + 1)[-c(1, bins + 1)],
                    type = 1, names = FALSE))
  }
  inner <- inner[inner < max(u)]
  if (!length(inner)) inner <- u[1]
  c(-Inf, inner, Inf)
}
apply_breaks <- function(x, br) {
  factor(cut(x, br, labels = paste0("b", seq_len(length(br) - 1))),
         levels = paste0("b", seq_len(length(br) - 1)))
}

t0 <- Sys.time()
breaks <- lapply(train[, safe, drop = FALSE], fit_breaks, bins = BN_BINS)
keep   <- names(breaks)[!vapply(breaks, is.null, logical(1))]
disc <- function(d) {
  out <- as.data.frame(lapply(keep, function(f) apply_breaks(d[[f]], breaks[[f]])),
                       stringsAsFactors = TRUE)
  names(out) <- keep
  out$label <- d$label
  out
}
train_d <- disc(train)
test_d  <- disc(test)
disc_sec <- as.numeric(difftime(Sys.time(), t0, units = "secs"))

fit_bn <- function(structure_fn) {
  t0 <- Sys.time()
  st  <- structure_fn(train_d, training = "label")
  fit <- bn.fit(st, train_d, method = "bayes", iss = BN_ISS)
  tr_sec <- as.numeric(difftime(Sys.time(), t0, units = "secs")) + disc_sec
  t0 <- Sys.time()
  pr <- predict(fit, test_d, prob = TRUE)
  pr_sec <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  prob <- t(attr(pr, "prob"))
  if (is.null(colnames(prob))) colnames(prob) <- levels(train_d$label)
  list(structure = st, prob = prob, train_sec = tr_sec, pred_sec = pr_sec)
}

tan <- fit_bn(tree.bayes)
evaluate_model("Bayesian Network (TAN)", tan$prob, tan$train_sec, tan$pred_sec, nrow(train))
a <- bnlearn::arcs(tan$structure)
bn_arcs <- tibble(from = unname(feat_map[a[, "from"]]), to = unname(feat_map[a[, "to"]])) |>
  filter(!is.na(from), !is.na(to))          # keeps feature->feature links (drops label->feature)

if (RUN_NAIVE_BAYES) {
  nb <- fit_bn(naive.bayes)
  evaluate_model("Naive Bayes (baseline)", nb$prob, nb$train_sec, nb$pred_sec, nrow(train))
}

# ---- 8. Statistical comparison (McNemar test on the shared test set) ---------
model_names <- names(results)
mc <- NULL
if (length(model_names) >= 2) {
  pairs <- utils::combn(model_names, 2, simplify = FALSE)
  mc <- dplyr::bind_rows(lapply(pairs, function(p) {
    ca <- results[[p[1]]]$correct
    cb <- results[[p[2]]]$correct
    only_a <- sum(ca & !cb)
    only_b <- sum(!ca & cb)
    pv <- tryCatch(
      mcnemar.test(table(factor(ca, c(TRUE, FALSE)), factor(cb, c(TRUE, FALSE))))$p.value,
      error = function(e) NA_real_)
    tibble(model_a = p[1], model_b = p[2], only_a_correct = only_a, only_b_correct = only_b,
           p_value = pv,
           verdict = dplyr::case_when(
             is.na(pv) | pv >= 0.05 ~ "No significant difference",
             only_a > only_b        ~ paste(p[1], "is better"),
             TRUE                   ~ paste(p[2], "is better")))
  }))
}

# ---- 9. Save -----------------------------------------------------------------
summary_tbl <- dplyr::bind_rows(lapply(results, `[[`, "summary"))
out <- list(
  summary    = summary_tbl,
  per_class  = dplyr::bind_rows(lapply(results, `[[`, "per_class")),
  confusion  = lapply(results, `[[`, "cm"),
  confusion_category = lapply(results, `[[`, "cm_category"),
  mcnemar    = mc,
  importance = dplyr::bind_rows(rf_imp, ada_imp),
  bn_arcs    = bn_arcs,
  rare_labels = rare_labels,
  labels     = lv,
  categories = cat_of,
  config     = list(seed = SEED, train_frac = TRAIN_FRAC, rf_trees = RF_TREES,
                    ada_iter = ADA_ITER, ada_depth = ADA_DEPTH, ada_train_cap = ADA_TRAIN_CAP,
                    bn_bins = BN_BINS, bn_iss = BN_ISS, rare_threshold = RARE_THRESHOLD,
                    n_train = nrow(train), n_test = nrow(test), n_features = length(feats),
                    created = format(Sys.time(), "%Y-%m-%d %H:%M"))
)
saveRDS(out, "outputs/model_comparison.rds")
utils::write.csv(summary_tbl, "outputs/model_comparison_summary.csv", row.names = FALSE)

cat("\n==== MODEL COMPARISON (same test set, ", nrow(test), " rows) ====\n", sep = "")
print(as.data.frame(dplyr::mutate(
  summary_tbl[, c("model", "accuracy", "balanced_accuracy", "macro_f1", "rare_macro_f1",
                  "category_macro_f1", "train_seconds")],
  dplyr::across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)
cat("\nTotal time:", round(as.numeric(difftime(Sys.time(), t_start, units = "mins")), 1), "minutes\n")
cat("Saved outputs/model_comparison.rds. Now add the dashboard page (comparison_page.R).\n")
