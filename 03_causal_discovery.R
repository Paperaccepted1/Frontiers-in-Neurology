# =============================================================================
# 03  Data-driven causal structure among shingles, headache and candidate
#     intermediate factors (NOTEARS), with split-sample SEM confirmation
#
# Design choices
#   * Split-sample design: the graph is learned in a discovery subsample and the
#     hypothesised pathways are tested in an independent validation subsample,
#     avoiding confirmation on the same data used for discovery.
#   * Mixed-type NOTEARS (least-squares loss for continuous nodes, logistic loss
#     for binary nodes) with background knowledge (age has no parents).
#   * Fixed, pre-specified penalty and edge threshold; a hyper-parameter grid is
#     reported as sensitivity analysis rather than tuned to a target edge count.
#   * Edge stability from non-parametric bootstrap re-estimation; a consensus
#     DAG retains edges selected in >= stability_cut of replicates.
#   * Bootstrap frequency is reported as stability, not as statistical
#     significance.
# =============================================================================

source("config.R")
source(file.path("R", "utils.R"))
source(file.path("R", "notears.R"))
suppressPackageStartupMessages(library(lavaan))

log_header("03  Causal structure discovery (NOTEARS) and SEM confirmation")
cfg <- CONFIG$notears

node_map <- c(
  Shingles = "Shingles", Headache = "Headache",
  Pain_Level = "Pain_Lev", Pain_Frequency = "Pain_Freq", Pain_Interference = "Pain_Int",
  Back_Pain = "Back_Pain", Dizziness = "Dizziness", Fatigue = "Fatigue",
  CRP = "CRP", Cystatin = "Cystatin", Rested_Feeling = "Rest_Feel",
  Sleep_Medication = "Sleep_Med", CESD_8 = "CESD", Total_Cognition = "Cognition",
  ADL_Total_Score = "ADL", Diabetes_Mellitus = "Diabetes", Cancer = "Cancer",
  Hypertension = "Hyperten", Heart_Disease = "Heart", Chronic_Lung_Disease = "Lung",
  BMI = "BMI", Age = "Age", Shingles_Vaccine = "Vaccine"
)

# ---- Data -------------------------------------------------------------------------------
dat <- load_analysis_data()
bl  <- dat[dat$Wave == CONFIG$waves[["t1"]], c("ID", intersect(names(node_map), names(dat)))]
n_before <- nrow(bl)
bl <- bl[stats::complete.cases(bl), ]
log_msg("Baseline participants: %d | complete cases: %d", n_before, nrow(bl))

for (v in intersect(CONFIG$log_transform, names(bl))) {
  if (any(bl[[v]] <= 0)) {
    bl[[v]] <- log1p(bl[[v]]); log_msg("%s: log(1 + x) transform (non-positive values present)", v)
  } else {
    bl[[v]] <- log(bl[[v]]); log_msg("%s: natural-log transform", v)
  }
}

set.seed(CONFIG$seed)
strata <- interaction(bl$Shingles, bl$Headache)
disc_idx <- unlist(lapply(split(seq_len(nrow(bl)), strata), function(ix) {
  ix[sample.int(length(ix), round(cfg$discovery_frac * length(ix)))]
}))
discovery  <- bl[disc_idx, ]
validation <- bl[-disc_idx, ]
log_msg("Discovery n = %d | validation n = %d", nrow(discovery), nrow(validation))

prep_matrix <- function(df) {
  df <- df[, names(node_map)[names(node_map) %in% names(df)]]
  binary <- vapply(df, is_binary, logical(1))
  X <- as.matrix(df)
  X[, !binary] <- scale(X[, !binary])
  colnames(X) <- node_map[colnames(X)]
  list(X = X, binary = binary)
}
prep <- prep_matrix(discovery)
X <- prep$X
nodes <- colnames(X)
forbid <- forbidden_matrix(nodes, node_map[intersect(cfg$exogenous_nodes, names(node_map))])
log_msg("Nodes: %d (binary: %d)", length(nodes), sum(prep$binary))

# ---- Main estimate ----------------------------------------------------------------------
t0 <- Sys.time()
main_fit <- notears_fit_cfg(X, prep$binary, forbid, cfg$lambda1, cfg)
W_est <- main_fit$W
log_msg("Main fit: %d edges | h = %.2e | converged = %s | %.1f s",
        sum(W_est != 0), main_fit$h, main_fit$converged,
        as.numeric(difftime(Sys.time(), t0, units = "secs")))

nt_files <- c("config.R", file.path("R", "utils.R"), file.path("R", "notears.R"))

# ---- Hyper-parameter sensitivity -----------------------------------------------------------
grid_res <- parallel_map(cfg$lambda_grid, function(l, X, binary, forbid, cfg) {
  f <- notears_fit_cfg(X, binary, forbid, l, cfg)
  data.frame(lambda1 = l, n_edges = sum(f$W != 0), h = f$h, converged = f$converged,
             Shingles_to_Headache = f$W["Shingles", "Headache"],
             Headache_to_Shingles = f$W["Headache", "Shingles"])
}, X = X, binary = prep$binary, forbid = forbid, cfg = cfg, source_files = nt_files)
lambda_sensitivity <- do.call(rbind, grid_res)
print(lambda_sensitivity)

# ---- Bootstrap stability ---------------------------------------------------------------------
log_msg("Bootstrap: %d replicates on %d cores", cfg$n_boot, CONFIG$n_cores)
t0 <- Sys.time()
boot_W <- parallel_map(seq_len(cfg$n_boot), function(b, X, binary, forbid, cfg) {
  idx <- sample.int(nrow(X), nrow(X), replace = TRUE)
  Xb <- X[idx, ]
  cont <- !binary
  Xb[, cont] <- scale(Xb[, cont])
  tryCatch(notears_fit_cfg(Xb, binary, forbid, cfg$lambda1, cfg)$W,
           error = function(e) NULL)
}, X = X, binary = prep$binary, forbid = forbid, cfg = cfg, source_files = nt_files)
n_failed <- sum(vapply(boot_W, is.null, logical(1)))
boot_W <- Filter(Negate(is.null), boot_W)
log_msg("Bootstrap finished in %.1f min (%d failed replicates)",
        as.numeric(difftime(Sys.time(), t0, units = "mins")), n_failed)

B <- length(boot_W)
freq_dir <- Reduce(`+`, lapply(boot_W, function(Wb) (Wb != 0) * 1)) / B
sum_w    <- Reduce(`+`, boot_W)
mean_w_when_selected <- ifelse(freq_dir > 0, sum_w / (freq_dir * B), 0)
freq_adj <- pmin(freq_dir + t(freq_dir), 1)
dimnames(freq_dir) <- dimnames(mean_w_when_selected) <- dimnames(freq_adj) <- list(nodes, nodes)

# ---- Edge table -----------------------------------------------------------------------------
idx <- which((freq_dir > 0 | W_est != 0) & row(freq_dir) != col(freq_dir), arr.ind = TRUE)
edges <- data.frame(
  From = nodes[idx[, 1]], To = nodes[idx[, 2]],
  Weight_main = W_est[idx],
  Weight_boot_mean = mean_w_when_selected[idx],
  Direction_freq = freq_dir[idx],
  Adjacency_freq = freq_adj[idx],
  stringsAsFactors = FALSE
)
edges$Direction_consistency <- ifelse(edges$Adjacency_freq > 0,
                                      edges$Direction_freq / edges$Adjacency_freq, NA)
edges$In_main_DAG <- edges$Weight_main != 0
edges$Stability_class <- cut(edges$Direction_freq, c(-Inf, 0.4, 0.6, 0.8, Inf),
                             labels = c("Unstable (<40%)", "Moderate (40-60%)",
                                        "Stable (60-80%)", "Highly stable (>=80%)"),
                             right = FALSE)
edges <- edges[order(-edges$Direction_freq, -abs(edges$Weight_boot_mean)), ]

# ---- Consensus DAG -----------------------------------------------------------------------------
W_cons <- ifelse(freq_dir >= cfg$stability_cut, mean_w_when_selected, 0)
diag(W_cons) <- 0
W_cons <- make_acyclic(W_cons, score = freq_dir)
dimnames(W_cons) <- list(nodes, nodes)
cons_edges <- edge_list(W_cons)
if (nrow(cons_edges) > 0) {
  cons_edges$Direction_freq <- freq_dir[cbind(match(cons_edges$From, nodes), match(cons_edges$To, nodes))]
}
log_msg("Consensus DAG (frequency >= %.0f%%): %d edges", 100 * cfg$stability_cut, nrow(cons_edges))

g <- igraph::graph_from_adjacency_matrix((W_cons != 0) * 1, mode = "directed")
network_metrics <- data.frame(
  Node        = nodes,
  In_degree   = igraph::degree(g, mode = "in"),
  Out_degree  = igraph::degree(g, mode = "out"),
  Betweenness = igraph::betweenness(g, directed = TRUE, normalized = TRUE),
  PageRank    = igraph::page_rank(g)$vector,
  row.names = NULL
)
network_metrics <- network_metrics[order(-(network_metrics$In_degree + network_metrics$Out_degree)), ]

# Directed paths Shingles -> Headache (consensus DAG)
path_tab <- data.frame()
paths <- igraph::all_simple_paths(g, from = "Shingles", to = "Headache", mode = "out", cutoff = 4)
for (p in paths) {
  nm <- names(p)
  pw <- prod(W_cons[cbind(nm[-length(nm)], nm[-1])])
  pf <- min(freq_dir[cbind(nm[-length(nm)], nm[-1])])
  path_tab <- rbind(path_tab, data.frame(Path = paste(nm, collapse = " -> "),
                                         Length = length(nm) - 1,
                                         Weight_product = pw,
                                         Weakest_link_freq = pf))
}
if (nrow(path_tab) > 0) path_tab <- path_tab[order(-abs(path_tab$Weight_product)), ]
log_msg("Directed Shingles -> Headache paths in consensus DAG: %d", nrow(path_tab))

# ---- Figure: consensus DAG ----------------------------------------------------------------------
plot_dag <- function(W, freq, file_stub) {
  gg <- igraph::graph_from_adjacency_matrix(abs(W), mode = "directed", weighted = TRUE)
  gg <- igraph::delete_vertices(gg, igraph::degree(gg) == 0 &
                                  !igraph::V(gg)$name %in% c("Shingles", "Headache"))
  if (igraph::ecount(gg) == 0) return(invisible(NULL))
  el <- igraph::as_edgelist(gg)
  sgn <- sign(W[el])
  fr  <- freq[el]
  lay <- igraph::layout_with_sugiyama(gg, hgap = 1)$layout
  slots <- diff(range(lay[, 1])) + 1
  box_w <- min(20, 170 / slots)
  lab_cex <- min(0.68, 0.68 * box_w / 18)
  vid <- match(el, igraph::V(gg)$name)
  span <- abs(lay[vid[seq_len(nrow(el))], 2] - lay[vid[nrow(el) + seq_len(nrow(el))], 2])
  vcol <- ifelse(igraph::V(gg)$name %in% c("Shingles", "Headache"), "#1c5cab", "#f0efec")
  lcol <- ifelse(igraph::V(gg)$name %in% c("Shingles", "Headache"), "white", "#1a1a19")
  draw <- function() {
    op <- graphics::par(mar = c(1, 1, 2, 1)); on.exit(graphics::par(op))
    plot(gg, layout = lay, vertex.color = vcol, vertex.frame.color = "#5f5e5a",
         vertex.label.color = lcol, vertex.label.cex = lab_cex, vertex.size = box_w,
         vertex.shape = "rectangle", vertex.size2 = 7, vertex.label.family = "sans",
         edge.color = ifelse(sgn > 0, "#2a78d6", "#eb6834"),
         edge.lty = ifelse(sgn > 0, 1, 2),
         edge.width = 0.8 + 3 * fr, edge.arrow.size = 0.35, edge.curved = ifelse(span > 1, 0.35, 0))
    graphics::legend("bottomleft", bty = "n", cex = 0.75,
                     legend = c("Positive edge", "Negative edge", "Width = bootstrap frequency"),
                     col = c("#2a78d6", "#eb6834", NA), lty = c(1, 2, NA), lwd = 2)
    graphics::title(sprintf("Consensus causal graph (edges selected in >= %.0f%% of bootstrap samples)",
                            100 * cfg$stability_cut), cex.main = 0.85, font.main = 1)
  }
  grDevices::pdf(paste0(file_stub, ".pdf"), width = 11, height = 7.5); draw(); grDevices::dev.off()
  grDevices::png(paste0(file_stub, ".png"), width = 3300, height = 2250, res = 300,
                 type = if (capabilities("cairo")) "cairo" else "Xlib")
  draw(); grDevices::dev.off()
  log_msg("Saved: %s.pdf/.png", file_stub)
}
plot_dag(W_cons, freq_dir, out_path("figures", "Figure_consensus_DAG"))

# ---- SEM confirmation in the validation subsample -------------------------------------------------
meds <- intersect(CONFIG$sem_mediators, names(validation))
scovs <- intersect(CONFIG$sem_covariates, names(validation))
val <- validation[, c("Shingles", "Headache", meds, scovs)]
cont_cols <- names(val)[!vapply(val, is_binary, logical(1))]
val[cont_cols] <- lapply(val[cont_cols], function(x) as.numeric(scale(x)))
ordered_vars <- c("Headache", meds[vapply(val[meds], is_binary, logical(1))])

k <- seq_along(meds)
cov_rhs <- paste(scovs, collapse = " + ")
sem_model <- paste(c(
  sprintf("%s ~ a%d*Shingles + %s", meds, k, cov_rhs),
  sprintf("Headache ~ c*Shingles + %s + %s", paste(sprintf("b%d*%s", k, meds), collapse = " + "), cov_rhs),
  if (length(meds) > 1) apply(utils::combn(meds, 2), 2, function(p) sprintf("%s ~~ %s", p[1], p[2])),
  sprintf("ind_%s := a%d*b%d", meds, k, k),
  sprintf("total_indirect := %s", paste(sprintf("a%d*b%d", k, k), collapse = " + ")),
  sprintf("total := c + %s", paste(sprintf("a%d*b%d", k, k), collapse = " + "))
), collapse = "\n")

log_msg("SEM confirmation: n = %d, bootstrap = %d", nrow(val), CONFIG$sem_n_boot)
sem_fit <- tryCatch(withCallingHandlers(
  sem(sem_model, data = val, ordered = ordered_vars, estimator = "DWLS",
      test = "scaled.shifted", information = "expected",
      parameterization = "theta", se = "bootstrap", bootstrap = CONFIG$sem_n_boot,
      parallel = if (CONFIG$n_cores > 1) "snow" else "no", ncpus = CONFIG$n_cores,
      iseed = CONFIG$seed),
  warning = function(w) if (grepl("information will be set", conditionMessage(w))) invokeRestart("muffleWarning")),
  error = function(e) { warning("SEM failed: ", conditionMessage(e)); NULL })

sem_paths <- sem_effects <- sem_fit_tab <- NULL
if (!is.null(sem_fit)) {
  pe <- parameterEstimates(sem_fit, ci = TRUE, boot.ci.type = "perc")
  ss <- standardizedSolution(sem_fit, type = "std.all")
  pe$Std_estimate <- ss$est.std[match(paste(pe$lhs, pe$op, pe$rhs), paste(ss$lhs, ss$op, ss$rhs))]
  sem_paths <- pe[pe$op == "~", c("lhs", "rhs", "est", "se", "ci.lower", "ci.upper", "pvalue", "Std_estimate")]
  names(sem_paths)[1:2] <- c("Outcome", "Predictor")
  sem_effects <- pe[pe$op == ":=", c("lhs", "est", "se", "ci.lower", "ci.upper", "pvalue", "Std_estimate")]
  names(sem_effects)[1] <- "Effect"
  sem_effects$`Estimate (95% bootstrap CI)` <- format_ci(sem_effects$est, sem_effects$ci.lower, sem_effects$ci.upper)
  fi <- c("chisq.scaled", "df.scaled", "pvalue.scaled", "cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr")
  sem_fit_tab <- data.frame(Index = fi, Value = round(unname(fitMeasures(sem_fit, fi)), 4))
  print(sem_effects[, c("Effect", "Estimate (95% bootstrap CI)", "pvalue")], row.names = FALSE)
}

# ---- Output ---------------------------------------------------------------------------------------
settings <- data.frame(
  Setting = c("Discovery n", "Validation n", "Nodes", "Binary nodes", "lambda1", "w_threshold",
              "Bootstrap replicates (successful)", "Consensus frequency cut-off",
              "Exogenous nodes", "Log-transformed", "Main-fit acyclicity h", "Main-fit converged"),
  Value = c(nrow(discovery), nrow(validation), length(nodes), sum(prep$binary), cfg$lambda1,
            cfg$w_threshold, B, cfg$stability_cut, paste(cfg$exogenous_nodes, collapse = ", "),
            paste(CONFIG$log_transform, collapse = ", "), signif(main_fit$h, 3), main_fit$converged)
)

save_workbook(list(
  Settings = settings,
  Edges_All = edges,
  Consensus_DAG_Edges = cons_edges,
  Network_Metrics = network_metrics,
  Shingles_Headache_Paths = path_tab,
  Lambda_Sensitivity = lambda_sensitivity,
  Adjacency_Main = data.frame(Node = nodes, round(W_est, 4), check.names = FALSE),
  Bootstrap_Frequency = data.frame(Node = nodes, round(freq_dir, 3), check.names = FALSE),
  SEM_Paths = sem_paths, SEM_Effects = sem_effects, SEM_Fit = sem_fit_tab
), out_path("tables", "Table3_causal_discovery.xlsx"))

if (!is.null(sem_effects)) {
  save_docx_tables(list(list(
    title = "Table 3. Split-sample SEM confirmation of pathways from shingles to headache",
    data = data.frame(Effect = sem_effects$Effect,
                      `Estimate (95% CI)` = sem_effects$`Estimate (95% bootstrap CI)`,
                      `Std estimate` = round(sem_effects$Std_estimate, 3),
                      `P value` = format_p(sem_effects$pvalue), check.names = FALSE),
    note = sprintf(paste("DWLS estimation (mean- and variance-adjusted test) in the validation subsample (n = %d), adjusted for %s;",
                         "percentile CIs from %d bootstrap replicates. Indirect effects are on the",
                         "latent-response (probit) scale."),
                   nrow(val), paste(label_of(scovs), collapse = ", "), CONFIG$sem_n_boot)
  )), out_path("tables", "Table3_SEM_confirmation.docx"))
}

save_session_info("03_causal_discovery")
