# Small report tables of a full run set, from the archive that collect_runs.R makes (annual.csv.gz is enough).
#   Rscript --vanilla calibration/transient/report_tables.R --archive <dir with annual.csv.gz> --to calibration/transient/results/<run set>
# Period means only. For every branch the median over the members comes first; the six climate models of an SSP are then given as median, lowest and highest.
# So the two spreads stay apart: gcm_min/gcm_max is the spread between climate models, member_p10/p90 (by branch) the spread between parameter sets.
# Variables graded None in variable_trust.csv are left out.
#   climate_effect_by_ssp.csv     scenario minus control at the same dose
#   climate_effect_by_branch.csv  the same for each climate model
#   dose_effect_by_ssp.csv        dosed / undosed ratio of TP and chlorophyll-a in the same climate, and against the undosed control climate
stopifnot(file.exists("calibration/transient/variable_trust.csv")); a <- commandArgs(TRUE)
opt <- function(k) { i <- match(paste0("--", k), a); if (is.na(i)) stop("--", k, " is needed"); a[i + 1] }
A <- utils::read.csv(file.path(opt("archive"), "annual.csv.gz")); to <- opt("to"); dir.create(to, recursive = TRUE, showWarnings = FALSE)
tr <- utils::read.csv("calibration/transient/variable_trust.csv"); v <- c("temp_surf", "temp_bot", "strat_days", "longest_strat", "oxy_bot", "anoxic_days", "longest_anoxic", "tp", "chla", "secchi", "tl_p", "tl_c", "tl_s", "tl_n", "tli3", "tli4", "tn", "drp")
stopifnot(v %in% names(A), !v %in% tr$variable[tr$trust == "None"], !anyNA(A[v]))
P <- list(`2027-46` = 2027:2046, `2041-60` = 2041:2060, `2065-84` = 2065:2084, `2065-74` = 2065:2074, `2075-84` = 2075:2084)
id <- c("member", "branch", "alum"); M <- do.call(rbind, lapply(names(P), function(p) { k <- A[A$hy %in% P[[p]], ]; stopifnot(table(paste(k$member, k$branch, k$alum)) == length(P[[p]])); cbind(period = p, stats::aggregate(k[v], k[id], mean)) }))
at <- function(b, al) match(paste(M$period, M$member, if (is.null(b)) M$branch else b, if (is.null(al)) M$alum else al), paste(M$period, M$member, M$branch, M$alum))
ssp <- ifelse(grepl("_ssp", M$branch), sub("^.*_", "", M$branch), NA); long <- function(x, keep, vv) do.call(rbind, lapply(vv, function(y) data.frame(M[keep, c("period", id)], ssp = ssp[keep], variable = y, x = x[keep, y])))
q <- function(z, p) stats::quantile(z, p, names = FALSE); r <- function(z) signif(z, 4)
by_branch <- function(L) { g <- split(L, L[c("variable", "period", "alum", "branch")], drop = TRUE)
  do.call(rbind, lapply(g, function(d) data.frame(d[1, c("variable", "period", "alum", "ssp", "branch")], members = nrow(d), median = stats::median(d$x), member_p10 = q(d$x, .1), member_p90 = q(d$x, .9), row.names = NULL))) }
by_ssp <- function(L, zero) { B <- by_branch(L); B <- B[!is.na(B$ssp), ]; g <- split(B, B[c("variable", "period", "alum", "ssp")], drop = TRUE)
  s <- do.call(rbind, lapply(g, function(d) data.frame(d[1, c("variable", "period", "alum", "ssp")], models = nrow(d), median = stats::median(d$median), gcm_min = min(d$median), gcm_max = max(d$median), row.names = NULL)))
  u <- stats::aggregate(list(share = L$x > zero), L[c("variable", "period", "alum", "ssp")], mean); names(u)[5] <- paste0("share_of_runs_above_", zero); merge(s, u, sort = TRUE) }
out <- function(d, f, col = "trust") { n <- c("median", "gcm_min", "gcm_max", "member_p10", "member_p90"); n <- intersect(n, names(d)); d[n] <- lapply(d[n], r); d$trust <- tr[[col]][match(d$variable, tr$variable)]
  k <- grep("^share", names(d)); d[k] <- round(d[k], 2); utils::write.csv(d, file.path(to, f), row.names = FALSE, quote = FALSE); cat(f, nrow(d), "rows\n") }
D <- M[v] - M[at("control", NULL), v]; k <- M$branch != "control"; L <- long(D, k, v)
out(by_ssp(L[!is.na(L$ssp), ], 0), "climate_effect_by_ssp.csv"); B <- by_branch(L[L$period %in% names(P)[1:3], ]); out(B[order(B$variable, B$period, B$alum, B$ssp, B$branch), ], "climate_effect_by_branch.csv")
w <- c("tp", "chla"); k <- M$alum != "D0" & !is.na(ssp)
s <- rbind(cbind(compared_with = "no alum, same climate", by_ssp(long(M[w] / M[at(NULL, "D0"), w], k, w), 1)), cbind(compared_with = "no alum, control climate", by_ssp(long(M[w] / M[at("control", "D0"), w], k, w), 1)))
out(s, "dose_effect_by_ssp.csv", "trust_alum")
