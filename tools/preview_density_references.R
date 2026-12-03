# Run from the package root after devtools::load_all(). Reference locations are
# illustrative supplied inputs, not statistics calculated by plot_density().
set.seed(24)
d <- expand.grid(observation = 1:100, task = c("A", "B"),
                 panel = c("Both groups", "Group A only"))
d <- d[!(d$panel == "Group A only" & d$task == "B"), ]
d$task <- factor(d$task, levels = c("A", "B"))
d$value <- rnorm(nrow(d), sd = .65) + ifelse(d$task == "A", -.35, .8)
d$weight <- 1 + d$observation %% 3
references <- data.frame(
  xintercept = c(0, -.2, .9, -.1),
  label = c("Probed reward", rep("Mean sibling reward", 3)),
  group = c(NA, "A", "B", "A"),
  panel = c(NA, "Both groups", "Both groups", "Group A only"))
p <- plot_density(d, "value", group = "task", weight = "weight",
  palette = "skyblue_orange", references = references,
  reference_linetypes = c("Probed reward" = "dashed", "Mean sibling reward" = "dotted"),
  group_legend_title = "Task", reference_legend_nrow = 2) +
  ggplot2::facet_wrap(~panel) + ggplot2::labs(x = "Value", y = "Density")
figure <- plot_layout(list(p), panel_width = 45, panel_height = 30,
  legend = "shared", legend_position = "bottom")
dir.create("tools/output/panels", recursive = TRUE, showWarnings = FALSE)
for (extension in c("png", "pdf")) {
  nice_save(file.path("tools/output/panels", paste0("density-references.", extension)), figure, dpi = 200)
  nice_save(file.path("tools/output/panels", paste0("density-reference-legend.", extension)), plot_legend(figure), dpi = 200)
}
nice_save("man/figures/density-references.svg", figure)
