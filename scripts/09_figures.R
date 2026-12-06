# 09_figures.R
# Figures for the report (ggplot2). Output: figures/*.pdf and *.png
source("R/setup.R")
dir.create("figures", showWarnings = FALSE)

# Colors: three conditions use the first three categorical slots; the two
# models use slots 1-2; ratings are a diverging scale (better = blue,
# expected = neutral gray, worse = red).
col_cond   <- c(sepsis = "#257de0", heart_failure = "#f47230", pneumonia = "#00b894")
col_model  <- c(fixed = "#257de0", shrinkage = "#f47230")
col_rating <- c(Better = "#257de0", Expected = "#cfcfcf", Worse = "#ec4647")
theme_report <- function(base = 9) {
  theme_minimal(base_size = base) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(color = "#ececec", linewidth = 0.3),
          axis.text = element_text(color = "#666666"), axis.title = element_text(color = "#444444"),
          strip.text = element_text(face = "bold", hjust = 0, color = "#191919"),
          legend.position = "top", legend.title = element_blank(),
          plot.margin = margin(4, 6, 4, 4))
}
save_fig <- function(p, name, w, h) {
  ggsave(sprintf("figures/%s.pdf", name), p, width = w, height = h)
  ggsave(sprintf("figures/%s.png", name), p, width = w, height = h, dpi = 200, bg = "white")
}

# Figure 1: volume and crude mortality over time (small multiples, one axis each)
dy <- fread("results/descriptives_by_year.csv")
long <- rbind(dy[, .(condition, year, measure = "Patients per year (thousands)", value = patients / 1000)],
              dy[, .(condition, year, measure = "Crude in-hospital mortality (%)", value = mortality_pct)])
long[, measure := factor(measure, c("Patients per year (thousands)", "Crude in-hospital mortality (%)"))]
ends <- long[year == 2023]
p1 <- ggplot(long, aes(year, value, color = condition)) +
  annotate("rect", xmin = 2019.5, xmax = 2020.5, ymin = -Inf, ymax = Inf, fill = "#f2f2f2") +
  geom_vline(xintercept = 2015.75, linetype = "dashed", linewidth = 0.3, color = "#9c9c9c") +
  geom_line(linewidth = 0.7) + geom_point(size = 1.2) +
  geom_text(data = ends, aes(label = condition_labels[condition]), hjust = -0.1, size = 2.6, show.legend = FALSE) +
  coord_cartesian(clip = "off") +
  facet_wrap(~measure, scales = "free_y") +
  scale_color_manual(values = col_cond, labels = condition_labels) +
  scale_x_continuous(breaks = seq(2009, 2023, 2), expand = expansion(mult = c(0.02, 0.3))) +
  labs(x = NULL, y = NULL) + theme_report() + theme(legend.position = "none")
save_fig(p1, "fig1_trends", 7, 2.4)

# Figure 2: bootstrap probability of each rating, sepsis 2021-2023
bs <- fread("results/bootstrap_summary.csv", colClasses = list(character = "facility"))
bs <- bs[condition == "sepsis" & era == "2021-2023" & !is.na(est)]
bs[, ord := frank(est, ties.method = "first"), by = model]
bs[, p_ne := pmax(0, 1 - p_better - p_expected - p_worse)]   # replicates where the hospital had 0 deaths
bl <- melt(bs, id.vars = c("model", "facility", "ord"), measure.vars = c("p_better", "p_expected", "p_worse", "p_ne"),
           variable.name = "rating", value.name = "p")
bl[, rating := factor(sub("p_", "", rating), c("better", "expected", "worse", "ne"),
                      c("Better", "Expected", "Worse", "Not estimable (0 deaths)"))]
bl[, model := factor(model, c("fixed", "shrinkage"), c("Fixed effects", "Shrinkage (random effects)"))]
p2 <- ggplot(bl, aes(ord, p, fill = rating)) +
  geom_col(width = 1, color = "white", linewidth = 0.05) +
  facet_wrap(~model, ncol = 1) +
  scale_fill_manual(values = c(col_rating, `Not estimable (0 deaths)` = "#7a7a7a")) +
  scale_y_continuous(labels = scales::percent, breaks = c(0, 0.5, 1), expand = c(0, 0)) +
  scale_x_continuous(expand = c(0.005, 0)) +
  labs(x = "Hospitals, ordered from lowest to highest estimated risk-adjusted mortality",
       y = "Share of 1,000\nbootstrap replicates") +
  theme_report() + theme(panel.grid.major.x = element_blank())
save_fig(p2, "fig2_bootstrap", 7, 3.0)

# Figure 3: rating agreement between consecutive 3-year windows, vs. the
# agreement the method reaches when nothing real changes (test-retest)
sp <- fread("results/stability_pairs.csv")
tr <- fread("results/test_retest.csv")[, .(kappa = mean(kappa)), by = .(condition, model)]
short <- function(w) sub("^20([0-9]{2})-20([0-9]{2})$", "'\\1-'\\2", w)
sp[, pair := factor(short(first), unique(short(first)))]
sp[, condition := factor(condition, conditions, condition_labels)]
tr[, condition := factor(condition, conditions, condition_labels)]
p3 <- ggplot(sp, aes(pair, kappa, color = model, group = model)) +
  geom_hline(data = tr, aes(yintercept = kappa, color = model), linetype = "dashed", linewidth = 0.4) +
  geom_line(linewidth = 0.7) + geom_point(size = 1.6) +
  facet_wrap(~condition) +
  scale_color_manual(values = col_model, labels = c(fixed = "Fixed effects", shrinkage = "Shrinkage")) +
  scale_y_continuous(limits = c(0, 0.85), breaks = seq(0, 0.8, 0.2)) +
  labs(x = "First 3-year window, compared with the next one ('17-'19 is compared with '21-'23)",
       y = "Cohen's kappa") + theme_report() +
  theme(axis.text.x = element_text(size = 6.5))
save_fig(p3, "fig3_stability", 7, 2.6)

# Figure 4: run time of one fixed-effects fit, by data layout and method
bm <- rbindlist(lapply(c("cells", "patients"), function(p) fread(sprintf("results/benchmark_%s.csv", p))))
bm[, unit := fifelse(grepl("patients", task), "Patient rows (352,292)", "Cells (81,106)")]
bm[, method := sub("fixed effects, (.*), (cells|patients)", "\\1", task)]
bm[, method := factor(method, rev(c("glm", "speedglm", "fastglm", "sparse IRLS")),
                      rev(c("glm (base R)", "speedglm", "fastglm", "sparse IRLS (ours)")))]
p4 <- ggplot(bm, aes(seconds, method, color = unit)) +
  geom_line(aes(group = method), color = "#cfcfcf", linewidth = 0.6) +
  geom_point(size = 2.6) +
  geom_text(aes(label = sprintf("%.1f", seconds)), vjust = -0.9, size = 2.3, color = "#444444", show.legend = FALSE) +
  scale_x_log10(breaks = c(0.3, 1, 3, 10, 30, 100), labels = c("0.3", "1", "3", "10", "30", "100"),
                expand = expansion(mult = c(0.06, 0.1))) +
  scale_color_manual(values = c("#f47230", "#257de0")) +
  labs(x = "Seconds per fit (log scale)", y = NULL) + theme_report()
save_fig(p4, "fig4_benchmark", 3.6, 2.4)
message("figures written")
