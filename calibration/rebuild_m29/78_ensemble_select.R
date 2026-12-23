# How many stage 4 parameter sets are needed to represent the parameter uncertainty in the scenarios? (Dec 24, autonomous session;
#   user: "assess how many parameter sets we should use to represent the parameter uncertainty? Ideally 10 or less")
#
# Pool: the final PEST++ IES posterior (calib_s4l_pest, last iteration, 32 members), each matched to its own run-log row (parameters and
#   scores from the same run; the ensemble files alone can pair them wrongly). Members whose fit is far outside the posterior (phi above
#   median + 3 MAD) or whose validation is poor (mean z^2 over the validation terms above median + 3 MAD) are dropped.
# Features describing a member: its 59 free parameters (log10 where log-transformed) and the fit of the targets that matter for the two
#   management questions (z of TP, TN, chl-a, Secchi, DRP, oxygen and internal-load terms, alum-era terms). Standardised over the pool.
# Subsets of n = 2..12 chosen by k-medoids (cluster::pam) on the standardised features (medoids: real members). For each n:
#   coverage = (5-95 % range in the subset) / (5-95 % range in the pool), per feature (median and 10th percentile over features);
#   mean shift = |subset mean - pool mean| / pool sd (max over features); and the same for 200 random subsets of size n (baseline).
# Scored on the target-fit features (what the predictions rest on): median coverage, 10th-percentile coverage, max mean shift; parameters:
#   median coverage and median shift. Recommended n: smallest n with target coverage median >= 0.85 and p10 >= 0.6, target max shift <= 0.5 sd,
#   parameter median coverage >= 0.8 (a max over 88 features from a 23-member pool is too noisy for a tighter shift rule).
# This measures how well a subset spans the calibrated uncertainty in parameters and fits. It does not test the scenario predictions
#   themselves: check that with a +2 C (68_) or climate-branch run on the chosen members against a larger set.
#   Rscript calibration/rebuild_m29/78_ensemble_select.R [it]    -> ensemble_select_coverage.csv, ensemble_members.csv,
#                                                                  pest_s4l/par_s4l_ens<k>.csv (one full parameter table per chosen member)
.libPaths(c("C:/Users/tadhg/AppData/Local/R/win-library/4.6", .libPaths()))
OUT <- "calibration/rebuild_m29"; P <- file.path(OUT, "pest_s4l"); D <- file.path(OUT, "calib_s4l_pest/pest/glm_aed")
a <- commandArgs(TRUE); it <- if (length(a)) as.integer(a[1]) else max(as.integer(sub("rb_s4l\\.(\\d+)\\.par\\.csv", "\\1", list.files(D, "^rb_s4l\\.\\d+\\.par\\.csv$"))))
set.seed(42)
W <- read.csv(file.path(P, "obs_terms.csv")); S <- read.csv(file.path(P, "free_spec.csv"), stringsAsFactors = FALSE)
pm <- read.csv(file.path(D, "rb_s4l_par_map.csv")); E <- read.csv(file.path(D, sprintf("rb_s4l.%d.par.csv", it)), check.names = FALSE)
X <- do.call(rbind, lapply(list.files(file.path(D, "runlog"), full.names = TRUE), read.csv, check.names = FALSE)); X <- X[X$fit < 900, ]
pc <- pm$name_full[match(names(E)[-1], pm$parnme)]; stopifnot(all(pc %in% names(X)))
# match each posterior member to its run-log row (relative parameter difference < 1e-5 on every parameter)
mt <- vapply(seq_len(nrow(E)), function(i) { v <- unlist(E[i, -1]); d <- apply(abs(sweep(as.matrix(X[, pc]), 2, v, "/") - 1), 1, max)
  j <- which.min(d); if (d[j] < 1e-5) j else NA_integer_ }, 0L)
cat(sprintf("iteration %d posterior: %d members, %d matched to run-log rows\n", it, nrow(E), sum(!is.na(mt))))
Pp <- X[mt[!is.na(mt)], ]; Pp$real <- E$real_name[!is.na(mt)]
# Dec 24: the run-log row with the lowest fit (114.7, logged 03:14) does not reproduce: the same parameters run as PEST runs them score 125.5
#   (byte-identical output from three routes; rows 2 and 3 reproduce within 0.1 and 1). Where a member was re-run and scored forward
#   (77_s4l_tests.R score -> s4l_tests_terms.csv, tag s4l_best = run-log row 1), its forward terms replace the logged ones.
ft <- file.path(OUT, "s4l_tests_terms.csv")
if (file.exists(ft)) { tt <- read.csv(ft); tt <- tt[tt$tag == "s4l_best", ]
  X1 <- X[order(X$fit), ][1, ]; j <- which(apply(abs(sweep(as.matrix(Pp[, pc]), 2, unlist(X1[pc]), "/") - 1), 1, max) < 1e-9)
  if (length(j) == 1 && nrow(tt)) { k <- intersect(tt$term, names(Pp)); Pp[j, k] <- tt$z[match(k, tt$term)]
    cal <- W$obsnme[W$weight > 0]; z <- unlist(Pp[j, cal]); z[!is.finite(z)] <- 10; old <- Pp$fit[j]; Pp$fit[j] <- sum((z * W$weight[W$weight > 0])^2)
    cat(sprintf("%s: logged fit %.1f replaced by the forward score %.1f\n", Pp$real[j], old, Pp$fit[j])) } }
val <- W$obsnme[W$obgnme == "val"]; Pp$valz <- rowMeans(pmin(as.matrix(Pp[, val])^2, 100), na.rm = TRUE)
mad3 <- function(x) median(x) + 3 * mad(x)
keep <- Pp$fit <= mad3(Pp$fit) & Pp$valz <= mad3(Pp$valz)
cat("dropped:", if (any(!keep)) paste(Pp$real[!keep], sprintf("(phi %.1f, val %.2f)", Pp$fit[!keep], Pp$valz[!keep]), collapse = "; ") else "none", "\n")
Pp <- Pp[keep, ]; Pp <- Pp[order(Pp$fit), ]; rownames(Pp) <- NULL
cat(sprintf("pool: %d members, phi %.1f-%.1f (median %.1f), validation mean z2 %.2f-%.2f\n", nrow(Pp), min(Pp$fit), max(Pp$fit), median(Pp$fit),
            min(Pp$valz), max(Pp$valz)))

key <- intersect(c("ann_tp", "seas_tp", "ann_tn", "ann_drp", "seas_drp", "ann_nh4", "ann_chla", "seas_chla", "chl_jfma", "secchi_mean",
  "wq_anox_frac_summer", "wq_do_decline_rate", "wq_ahod", "wq_bot_nh4_max", "wq_excess_nh4_jf", "pre_bot_drp_max", "pre_exc_drp_jf",
  "tp_alum_ratio", "tp_int_alum", "hyp_flux_drp", "chl_int_alum", "tn_int_alum", "drp_tp_alum", "a3_ann_drp", "phy_DJF_cyano",
  "val_ann_tp", "val_ann_chla", "val_wq_anox_frac_summer", "v3_ann_tp"), names(Pp))
lg <- S$trans[match(pc, paste0(S$group, "/", S$name, "[", S$index, "]"))] == "log"
F <- cbind(as.matrix(Pp[, pc]), as.matrix(Pp[, key])); F[, seq_along(pc)][, which(lg)] <- log10(F[, seq_along(pc)][, which(lg)])
sdv <- apply(F, 2, sd); F <- F[, sdv > 0, drop = FALSE]; Z <- scale(F)
q <- function(x) diff(quantile(x, c(0.05, 0.95), names = FALSE))
isT <- colnames(Z) %in% key                                              # target-fit features (the rest: parameters)
score <- function(idx) { cov <- vapply(seq_len(ncol(Z)), function(j) q(Z[idx, j]) / q(Z[, j]), 0); sh <- abs(colMeans(Z[idx, , drop = FALSE]))
  c(cov_med = median(cov[isT]), cov_p10 = unname(quantile(cov[isT], 0.1)), shift_max = max(sh[isT]),
    par_cov_med = median(cov[!isT]), par_shift_med = median(sh[!isT])) }
pick <- function(n) { if (n >= nrow(Z)) return(seq_len(nrow(Z))); p <- cluster::pam(Z, k = n)$id.med
  sort(unique(p)) }
R <- do.call(rbind, lapply(2:min(12, nrow(Z)), function(n) { idx <- pick(n); s <- score(idx)
  rnd <- t(replicate(200, score(sample(nrow(Z), n))))
  data.frame(n = n, cov_med = s[["cov_med"]], cov_p10 = s[["cov_p10"]], shift_max = s[["shift_max"]], par_cov_med = s[["par_cov_med"]],
             par_shift_med = s[["par_shift_med"]], rand_cov_med = median(rnd[, "cov_med"]), rand_cov_p10 = median(rnd[, "cov_p10"]),
             rand_shift_max = median(rnd[, "shift_max"]),
             members = paste(Pp$real[idx], collapse = " ")) }))
ok <- R$cov_med >= 0.85 & R$cov_p10 >= 0.6 & R$shift_max <= 0.5 & R$par_cov_med >= 0.8
nrec <- if (any(ok)) min(R$n[ok]) else NA
options(width = 200); print(within(R, members <- substr(members, 1, 60)), digits = 3, row.names = FALSE)
cat("recommended n:", nrec, "\n")
write.csv(R, file.path(OUT, "ensemble_select_coverage.csv"), row.names = FALSE)
if (is.finite(nrec)) {
  idx <- pick(nrec); M <- Pp[idx, c("real", "fit", "valz", intersect(W$obsnme, names(Pp)))]; M$rank_phi <- idx   # all terms (76_ TRUST_ENSEMBLE)
  write.csv(M, file.path(OUT, "ensemble_members.csv"), row.names = FALSE)
  st0 <- read.csv(file.path(P, "par_start.csv"), stringsAsFactors = FALSE)
  for (k in seq_along(idx)) { st <- st0
    for (i in seq_len(nrow(S))) { kk <- st$file == S$file[i] & st$name == S$name[i] & (st$group %in% S$group[i] | (is.na(st$group) & is.na(S$group[i]))) &
        (if (is.na(S$index[i])) TRUE else st$index %in% S$index[i]); stopifnot(sum(kk) == 1)
      st$value[kk] <- Pp[idx[k], paste0(S$group[i], "/", S$name[i], "[", S$index[i], "]")] }
    st$min <- st$max <- st$value; write.csv(st, file.path(P, sprintf("par_s4l_ens%02d.csv", k)), row.names = FALSE) }
  cat("members:\n"); print(M[, c("real", "rank_phi", "fit", "valz", intersect(c("ann_tp", "tp_alum_ratio", "ann_chla", "wq_anox_frac_summer"), names(M)))], digits = 3, row.names = FALSE)
}
