# Hex logo ----------------------------------------------------------------
#
# Builds man/figures/logo.png. Each bar is one socioeconomic class, from A at
# the top to DE at the bottom, and its base is proportional to the class's
# share of Brazilian households (CCEB 2026 edition). Colours come from
# ekioplot; the wordmark is set in Futura, a macOS system font.
#
# Run from the package root: source("data-raw/hexlogo.R")

library(ggplot2)

# Colours -------------------------------------------------------------------

navy <- "#1E3A5F"
cream <- "#F5F0E8"
ink <- "#111111"

# Data ----------------------------------------------------------------------

# cceb_get("distribution", edition = 2026), geo_level "country".
classes <- data.frame(
  class = c("A", "B1", "B2", "C1", "C2", "DE"),
  share = c(0.036, 0.049, 0.151, 0.212, 0.281, 0.271),
  fill = c("#82B5DA", "#3C9E9F", "#407D51", "#D2A745", "#CF7126", "#AF4942")
)

# Geometry ------------------------------------------------------------------

# Everything lives in a pointy-top hexagon of circumradius 1.
hex_angles <- pi / 2 + (0:5) * pi / 3
hex <- data.frame(x = cos(hex_angles), y = sin(hex_angles))

bar_height <- 0.13
bar_gap <- 0.035
stack_top <- 0.8
max_width <- 1.35

# The sides lean in at 60 degrees, the same angle as the sticker's edges.
lean <- bar_height / tan(pi / 3)

make_trapezoid <- function(i) {
  half <- classes$share[i] / max(classes$share) * max_width / 2
  top <- stack_top - (i - 1) * (bar_height + bar_gap)
  return(data.frame(
    class = classes$class[i],
    fill = classes$fill[i],
    x = c(-half, half, half - lean, -half + lean),
    y = c(top - bar_height, top - bar_height, top, top)
  ))
}

bars <- do.call(rbind, lapply(seq_len(nrow(classes)), make_trapezoid))

# Plot ----------------------------------------------------------------------

logo <- ggplot(mapping = aes(x, y)) +
  geom_polygon(data = hex, fill = navy) +
  geom_polygon(data = bars, aes(group = class, fill = fill)) +
  annotate(
    "text",
    x = 0,
    y = -0.41,
    label = "criteriobrasil",
    family = "Futura",
    fontface = "bold",
    color = cream,
    size = 5.2
  ) +
  geom_polygon(data = hex, fill = NA, color = ink, linewidth = 2.2) +
  scale_fill_identity() +
  coord_fixed(xlim = c(-0.9, 0.9), ylim = c(-1.04, 1.04), expand = FALSE) +
  theme_void() +
  theme(plot.margin = margin(0, 0, 0, 0))

# Save ----------------------------------------------------------------------

# Same size as a hexSticker sticker.
logo_path <- here::here("man", "figures", "logo.png")

ggsave(
  logo_path,
  logo,
  width = 43.9,
  height = 50.8,
  units = "mm",
  dpi = 400,
  bg = "transparent",
  device = ragg::agg_png
)

cli::cli_alert_success("Hex logo saved to {.path {logo_path}}")
