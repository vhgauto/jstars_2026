# paquetes ---------------------------------------------------------------

library(ggtext)
library(tidyverse)

# datos ------------------------------------------------------------------

intervalos <- read_csv(
  "datos/jstars_turb_pred_intervalos.csv",
  show_col_types = FALSE
)

g <- ggplot(intervalos, aes(acolite_B05, turb)) +
  geom_line(aes(y = fit, linetype = "Estimated")) +
  geom_line(aes(y = lwr, group = tipo, linetype = tipo)) +
  geom_line(aes(y = upr, group = tipo, linetype = tipo)) +
  geom_point(size = 3, alpha = .4) +
  annotate(
    geom = "label",
    x = I(.99),
    y = I(-.03),
    label = "log scale",
    fill = alpha("white", .75),
    border.color = NA,
    vjust = -.4,
    family = "Times New Roman",
    size = 7,
    size.unit = "pt",
    hjust = 1
  ) +
  annotate(
    geom = "label",
    x = I(-.03),
    y = I(.99),
    label = "log scale",
    fill = alpha("white", .75),
    border.color = NA,
    vjust = 1.2,
    family = "Times New Roman",
    size = 7,
    size.unit = "pt",
    hjust = 1,
    angle = 90
  ) +
  scale_x_log10() +
  scale_y_log10() +
  scale_linetype_manual(
    breaks = c("Estimated", "Confidence", "Prediction"),
    values = c("solid", "11", "55"),
    name = NULL
  ) +
  # coord_cartesian(xlim = c(.02, .3)) +
  labs(
    x = "&rho;<sub>*w*</sub>, &nbsp; **B05**<sub>ACOLITE</sub>",
    y = "Measured turbidity (NTU)"
  ) +
  ggthemes::theme_few(base_family = "serif", base_size = 7) +
  theme(
    plot.background = element_blank(),
    aspect.ratio = 1,
    axis.title.x = element_markdown(margin = margin(t = -2)),
    axis.title.y.left = element_text(margin = margin(l = -5, r = -2)),
    axis.text.x = element_text(color = "black", margin = margin(t = 1)),
    axis.text.y = element_text(color = "black", margin = margin(r = 1)),
    axis.ticks = element_blank(),
    panel.background = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "black", linewidth = .03),
    panel.border = element_rect(linewidth = .1),
    legend.position = "inside",
    legend.position.inside = c(.12, .99),
    legend.justification.inside = c(0, 1),
    legend.background = element_rect(fill = alpha("white", .75)),
    # legend.key = element_rect(fill = alpha("white", .75), color = NA),
    legend.key = element_blank(),
    legend.key.width = unit(20, "pt"),
    legend.key.height = unit(5, "pt"),
    legend.margin = margin(0, 0, 0, 0),
    legend.text = element_text(size = 8)
  )

ggsave(
  plot = g,
  filename = "fig/turb_VS_B05_LOG.pdf",
  width = 1500,
  height = 1500,
  device = cairo_pdf,
  units = "px",
  dpi = 600
)

browseURL("fig/turb_VS_B05_LOG.pdf")
