# paquetes ---------------------------------------------------------------

library(ggtext)
library(tidyverse)

# datos ------------------------------------------------------------------

pred <- read_csv("datos/jstars_turb_pred.csv", show_col_types = FALSE) |>
  mutate(
    across(
      .cols = c(.pred, log_turb),
      .fns = exp
    )
  )

coef <- lm(.pred ~ log_turb, data = pred) |>
  broom::tidy() |>
  pull(estimate)

etq_rmse <- yardstick::rmse(pred, log_turb, .pred)$.estimate |>
  round(x = _, digits = 1) |>
  format(x = _, nsmall = 1)
etq_r2 <- yardstick::rsq(pred, log_turb, .pred)$.estimate |>
  round(x = _, digits = 3) |>
  format(x = _, nsmall = 3)

etq_n <- nrow(pred)

etq <- glue::glue(
  "RMSE = {etq_rmse} NTU<br>",
  "R<sup>2</sup> = {etq_r2}<br>",
  "n = {etq_n}"
)

# figura -----------------------------------------------------------------

g <- ggplot(pred, aes(log_turb, .pred)) +
  geom_abline(linetype = 2, linewidth = .3, color = "grey80") +
  geom_abline(
    linetype = 1,
    slope = coef[2],
    intercept = coef[1],
    linewidth = .3,
    color = "grey60"
  ) +
  geom_point(size = 2, alpha = .4) +
  annotate(
    geom = "label",
    x = I(.9),
    y = I(.86),
    label = "y = x",
    fill = alpha("white", .75),
    border.color = NA,
    vjust = -.6,
    family = "serif",
    size = 6 / .pt,
    angle = 45
  ) +
  annotate(
    geom = "richtext",
    x = I(0),
    y = I(1),
    label = etq,
    hjust = 0,
    vjust = 1,
    family = "serif",
    size = 6 / .pt,
    label.color = NA,
    fill = alpha("white", .75)
  ) +
  scale_y_continuous(breaks = seq(0, 400, 50)) +
  scale_x_continuous(breaks = seq(0, 400, 50)) +
  coord_cartesian(
    xlim = c(-2, 400),
    ylim = c(-2, 400),
    expand = FALSE,
    clip = "off"
  ) +
  labs(
    x = "Measured turbidity (NTU)",
    y = "Estimated turbidity (NTU)"
  ) +
  ggthemes::theme_few(base_family = "serif", base_size = 7) +
  theme(
    plot.background = element_blank(),
    plot.margin = margin(r = 4.5, l = 1),
    aspect.ratio = 1,
    axis.title = element_markdown(),
    axis.text.x = element_text(color = "black", margin = margin(t = 1)),
    axis.text.y = element_text(color = "black", margin = margin(r = 1)),
    axis.ticks = element_blank(),
    panel.background = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "black", linewidth = .03),
    panel.border = element_rect(linewidth = .1),
    legend.position = "inside",
    legend.position.inside = c(.2, .99),
    legend.justification.inside = c(0, 1),
    legend.background = element_blank(),
    legend.key.width = unit(1, "cm"),
    legend.margin = margin(0, 0, 0, 0)
  )

ggsave(
  plot = g,
  filename = "fig/turb_vs_pred.pdf",
  width = 1500,
  height = 1500,
  device = cairo_pdf,
  units = "px",
  dpi = 600
)

browseURL("fig/turb_vs_pred.pdf")
