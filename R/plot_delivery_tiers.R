#' Schematic of the inflow delivery tiers (climate-impact-strategy.qmd)
#'
#' Two panels: (a) which steps of the climate -> catchment -> alum -> lake
#' chain each tier includes; (b) an illustrative annual TN load under each
#' tier. Panel (b) uses made-up shapes, not model results: it shows that the
#' ratio delivery (T2) holds the load at source-year levels, that T2L adds
#' the legacy N trend back, and that T3 adds a land-use pathway on top.
#'
#' Run: source("R/plot_delivery_tiers.R"); save_delivery_tiers()
plot_delivery_tiers <- function(base_size = 13) {
  okabe <- c(T1 = "#999999", Pilot = "#E69F00", T2 = "#0072B2",
             T2L = "#D55E00", T3 = "#009E73")
  tiers <- c("T1", "Pilot", "T2", "T2L", "T3")
  steps <- c("Lake weather\n+ GCM deltas", "Inflow change\nfrom lake rain",
             "Catchment\nmodel", "Ratio to\nno-delta run", "Legacy N\ntrend",
             "Land-use\npathway", "Alum step", "Lake model")
  inc <- rbind(
    T1    = c(1, 0, 0, 0, 0, 0, 1, 1),
    Pilot = c(1, 1, 0, 0, 0, 0, 1, 1),
    T2    = c(1, 0, 1, 1, 0, 0, 1, 1),
    T2L   = c(1, 0, 1, 1, 1, 0, 1, 1),
    T3    = c(1, 0, 1, 1, 1, 1, 1, 1))
  m <- data.frame(tier = rep(tiers, times = length(steps)),
                  step = rep(steps, each = length(tiers)),
                  on = as.vector(inc[tiers, ]))
  m$tier <- factor(m$tier, rev(tiers)); m$step <- factor(m$step, steps)
  m$fill <- ifelse(m$on == 1, as.character(m$tier), "none")
  status <- data.frame(
    tier = factor(tiers, rev(tiers)),
    lab = c("available now", "pilot runs only", "climate effect,\nlegacy removed",
            "production path", "optional factorial"))

  pa <- ggplot2::ggplot(m, ggplot2::aes(step, tier)) +
    ggplot2::geom_tile(ggplot2::aes(fill = fill), colour = "white", linewidth = 1.2) +
    ggplot2::geom_text(data = status, ggplot2::aes(x = length(steps) + 0.65, y = tier, label = lab),
                       hjust = 0, size = base_size / 3.6, lineheight = 0.85) +
    ggplot2::scale_fill_manual(values = c(okabe, none = "grey93"), guide = "none") +
    ggplot2::scale_x_discrete(position = "top") +
    ggplot2::coord_cartesian(xlim = c(0.5, length(steps) + 2.4), clip = "off") +
    ggplot2::labs(x = NULL, y = NULL, title = "(a) What each tier includes") +
    ggplot2::theme_minimal(base_size) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   axis.text.x.top = ggplot2::element_text(size = base_size * 0.75, lineheight = 0.85),
                   axis.text.y = ggplot2::element_text(face = "bold"),
                   plot.title.position = "plot")

  # (b) illustrative TN load index (2026 = 1); smooth shapes only
  hy <- 1980:2026; fy <- 2026:2084
  hist <- data.frame(year = hy, tier = "Historical (real)",
                     y = 0.78 + 0.22 * (hy - 1980) / 46 + 0.03 * sin(2 * pi * (hy - 1980) / 7))
  pool <- mean(0.78 + 0.22 * (hy[hy >= 1980 & hy <= 2025] - 1980) / 46)
  clim <- 1 + 0.06 * (fy - 2026) / 58                      # climate ratio
  legacy <- 1 + 0.12 * (1 - exp(-(fy - 2026) / 35))        # smoothed no-delta trend / 2026
  landuse <- ifelse(fy < 2032, 1, 1 - 0.15 * pmin(1, (fy - 2032) / 30))
  fut <- rbind(
    data.frame(year = fy, tier = "T1", y = pool),
    data.frame(year = fy, tier = "T2", y = pool * clim),
    data.frame(year = fy, tier = "T2L", y = clim * legacy),
    data.frame(year = fy, tier = "T3", y = clim * legacy * landuse))
  d <- rbind(hist, fut)
  d$tier <- factor(d$tier, c("Historical (real)", "T1", "T2", "T2L", "T3"))
  ends <- fut[fut$year == max(fy), ]
  pb <- ggplot2::ggplot(d, ggplot2::aes(year, y, colour = tier)) +
    ggplot2::annotate("rect", xmin = 2026, xmax = 2084, ymin = -Inf, ymax = Inf,
                      fill = "grey96") +
    ggplot2::geom_vline(xintercept = 2026.5, linetype = 2, colour = "grey40") +
    ggplot2::annotate("text", x = 2027.5, y = 1.27, label = "branch point\n1 Jul 2026",
                      hjust = 0, size = base_size / 3.6, colour = "grey30", lineheight = 0.85) +
    ggplot2::geom_line(linewidth = 1.3) +
    ggplot2::geom_text(data = ends, ggplot2::aes(label = tier), hjust = -0.25,
                       fontface = "bold", size = base_size / 3.2, show.legend = FALSE) +
    ggplot2::annotate("segment", x = 2060, xend = 2060, y = pool * (1 + 0.06 * 34 / 58) + 0.01,
                      yend = (1 + 0.06 * 34 / 58) * (1 + 0.12 * (1 - exp(-34 / 35))) - 0.01,
                      arrow = grid::arrow(length = grid::unit(0.18, "cm"), ends = "both"),
                      colour = "grey30") +
    ggplot2::annotate("text", x = 2061, y = 1.06, label = "legacy N removed by the\nratio, added back in T2L",
                      hjust = 0, size = base_size / 3.8, colour = "grey30", lineheight = 0.85) +
    ggplot2::scale_colour_manual(values = c(`Historical (real)` = "black", okabe[-2]), guide = "none") +
    ggplot2::scale_x_continuous(breaks = c(1980, 2000, 2026, 2056, 2084),
                                expand = ggplot2::expansion(mult = c(0.01, 0.06))) +
    ggplot2::scale_y_continuous(breaks = NULL) +
    ggplot2::labs(x = NULL, y = "Annual TN load to the lake",
                  title = "(b) Illustrative TN load under each tier (schematic, not results)") +
    ggplot2::theme_minimal(base_size) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), plot.title.position = "plot")

  patchwork::wrap_plots(pa, pb, ncol = 1, heights = c(1, 1.15))
}

save_delivery_tiers <- function(file = here::here("website", "figures", "delivery_tiers.png")) {
  ggplot2::ggsave(file, plot_delivery_tiers(), width = 11, height = 9, dpi = 150, bg = "white")
  file
}
