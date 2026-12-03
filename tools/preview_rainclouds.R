# Run from the package root after devtools::load_all().
set.seed(53)
d <- expand.grid(subject = 1:35, task = c("A", "B"), session = c("first", "second"))
d$value <- with(d, rnorm(nrow(d), sd = .55) + (task == "B") + .4 * (session == "second"))
p <- plot_raincloud(d, "task", "value", group = "task", subgroup = "session",
  palette = "blue_yellow_2") +
  ggplot2::labs(x = "Task", y = "Value")
dir.create("tools/output/panels", recursive = TRUE, showWarnings = FALSE)
for (extension in c("png", "pdf")) {
  nice_save(file.path("tools/output/panels", paste0("rainclouds.", extension)), p,
    layout = "full col", dpi = 240, bg = "white")
}
nice_save("man/figures/rainclouds.svg", p, bg = "white")
