#!/usr/bin/env Rscript
# Run after check_results.R and check_qmap.R
suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
})
read_table <- function(x) read.csv(file.path("review/tables", paste0(x, ".csv")))
ink <- "#172E46"
blue <- "#176399"
teal <- "#007965"
amber <- "#BD551C"
theme_set(theme_minimal(base_size = 12) +
  theme(text = element_text(colour = ink), axis.text = element_text(colour = ink),
        panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = "#DEE6EA"),
        plot.title = element_text(face = "bold", size = 14, margin = margin(b = 6)),
        plot.subtitle = element_text(size = 10, colour = "#4D6373", margin = margin(b = 12)),
        plot.title.position = "plot", plot.margin = margin(13, 24, 12, 14),
        axis.title = element_text(size = 10), axis.title.y = element_blank()))
s <- subset(read_table("participant_contrasts"), scale == "raw" & !startsWith(group, "omit"))
s$label <- ifelse(s$group == "pooled", "Pooled", tools::toTitleCase(s$group))
s$label <- factor(s$label, levels = c("Pooled","Zeng","Zhang","Yang","Flanker","Primeprobe"))
p1 <- ggplot(s, aes(contrast, label)) +
  geom_vline(xintercept = 0, colour = ink) +
  geom_segment(aes(x = low, xend = high, yend = label), linewidth = 1, colour = teal) +
  geom_point(aes(shape = group == "pooled"), size = 3.2, colour = teal, show.legend = FALSE) +
  geom_text(aes(x = high, label = sprintf("%.1f", contrast)), hjust = -0.15, size = 3.5, colour = ink) +
  scale_x_continuous(breaks = seq(-30, 0, 10), limits = c(-30, 0)) +
  labs(title = "The contrast is negative in all five studies",
       subtitle = "Mean and 95% t interval across participants, before outlier filtering",
       x = "Interaction in milliseconds")
b <- subset(read_table("rmanova_by_filter"), strip_method == "additive_qmap" & transformation == "log_rt")
b$label <- reorder(gsub("_", " ", sub("^range_", "200-", sub("^mad", "MAD", sub("^sd", "SD", b$outlier)))), b$rate)
p2 <- ggplot(b, aes(rate, label)) +
  geom_segment(aes(x = 0, xend = rate, yend = label), colour = "#CFDDE5", linewidth = 1.25) +
  geom_point(colour = blue, size = 2.6) +
  geom_text(aes(label = sprintf("%.1f%%", rate * 100)), hjust = -0.22, size = 3.1, colour = ink) +
  scale_x_continuous(limits = c(0, 1.16), breaks = (0:4)/4, labels = scales::label_percent(), expand = c(.01, 0)) +
  labs(title = "Filtering changes rejection after mapping",
       subtitle = "Log RT, additive quantile mapping and rmANOVA, 1,101 fits per row",
       x = "Share with p < .05 across sample fractions")
e <- subset(read_table("sampling_experiment"), fraction < 1)
long <- rbind(data.frame(e, rate = e$centered_raw, scheme = "Without replacement"),
              data.frame(e, rate = e$centered_raw_with_replacement, scheme = "With replacement"))
p3 <- ggplot(long, aes(fraction, rate, colour = scheme)) +
  geom_hline(yintercept = .05, colour = "#738796", linetype = "dashed") +
  geom_line(linewidth = 1.15) + geom_point(size = 2.8) +
  scale_colour_manual(values = c("With replacement" = teal, "Without replacement" = amber)) +
  scale_x_continuous(breaks = e$fraction, labels = scales::label_percent()) +
  scale_y_continuous(limits = c(0, .065), breaks = (0:3)*.02, labels = scales::label_percent()) +
  labs(title = "Sampling changes the rejection rate even when the pool mean is exactly zero",
       subtitle = "Separate experiment using centered raw contrasts and a two-sided t test. Each point uses 5,000 draws. Dashed line marks 5%.",
       x = "Sample size as a share of the 1,701 participants", y = "Share with p < .05", colour = NULL) +
  theme(legend.position = "top", legend.justification = "left", legend.margin = margin(0,0,0,0),
        panel.grid.major.y = element_line(colour = "#DEE6EA"), panel.grid.major.x = element_blank(),
        axis.title.y = element_text(size = 10, angle = 90, margin = margin(r = 8)))
fig <- (p1 | p2) / p3 + plot_layout(heights = c(1.15,1))
ggsave("review/evidence.pdf", fig, width = 13, height = 8.2, bg = "white",
       device = grDevices::pdf, family = "Helvetica", useDingbats = FALSE)
if (nzchar(Sys.which("pdftoppm"))) {
  stopifnot(system2("pdftoppm", c("-png", "-r", "150", "-singlefile",
                                  "review/evidence.pdf", "review/evidence")) == 0L)
}
