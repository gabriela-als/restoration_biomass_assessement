# =============================================================================
# fig-4a — Euler diagram: Height, Diameter (DBH) and Wood density
#
# Circle areas are proportional to the number of studies: centres and radii
# come from an eulerr fit of the region counts, and everything is then drawn
# with ggforce/ggfx so colours, outlines, shadow and labels stay fully custom.
# Region counts are computed from `dados` when it is available (figures.qmd);
# otherwise the published counts below are used.
#
# Run from the repository root:
#   Rscript R/fig-4a-euler.R
# Sourcing it from figures.qmd also leaves the plot in `p_euler`.
#
# Tuning
#   - Fill colour / transparency .... `circles$col`, `circles$alpha`
#   - Outline width ................. `OUTLINE_LW`
#   - Shadow ........................ `SHADOW`
#   - Number / label size ........... `NUMBER_SIZE`, `LABEL_SIZE`
#   - Where each external label sits  `labels$angle` (degrees, counter-clockwise
#                                     from 3 o'clock, on that set's circle)
#   - Leader length / label gap ..... `LEADER`, `LABEL_GAP`
# =============================================================================

# --- 1. Packages -------------------------------------------------------------
pkgs <- c("ggplot2", "ggforce", "ggfx", "svglite", "ragg", "eulerr")
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs)) install.packages(missing_pkgs)
library(ggplot2)
library(ggforce)
library(ggfx)

# --- 2. Region counts --------------------------------------------------------
if (exists("dados") && exists("yn")) {
  H_ids <- dados$id[yn(dados[["height inclusion"]]) == "Y"]
  D_ids <- dados$id[yn(dados[["DBH inclusion"]]) == "Y"]
  W_ids <- dados$id[yn(dados[["wood density inclusion"]]) == "Y"]
  counts <- c(
    "H"     = length(setdiff(H_ids, union(D_ids, W_ids))),
    "D"     = length(setdiff(D_ids, union(H_ids, W_ids))),
    "W"     = length(setdiff(W_ids, union(H_ids, D_ids))),
    "H&D"   = length(setdiff(intersect(H_ids, D_ids), W_ids)),
    "H&W"   = length(setdiff(intersect(H_ids, W_ids), D_ids)),
    "D&W"   = length(setdiff(intersect(D_ids, W_ids), H_ids)),
    "H&D&W" = length(Reduce(intersect, list(H_ids, D_ids, W_ids)))
  )
} else {
  # Published counts, used only when the script runs without the data.
  counts <- c("H" = 1, "D" = 27, "W" = 0, "H&D" = 26, "H&W" = 0,
              "D&W" = 19, "H&D&W" = 40)
}

# --- 3. Area-proportional geometry -------------------------------------------
fit <- eulerr::euler(counts)
fit_data <- plot(fit, quantities = TRUE)$data
shp <- fit_data$shapes
rownames(shp) <- rownames(fit$ellipses)

# Drawing order: DBH, then Height, then Wood density.
circles <- data.frame(
  set   = c("D", "H", "W"),
  col   = c("#EBB216", "#14967F", "#E64B1C"),
  alpha = c( 0.35,      0.25,      0.38)
)
circles$x0 <- shp[circles$set, "h"]
circles$y0 <- shp[circles$set, "k"]
circles$r  <- shp[circles$set, "a"]
OUTLINE_LW <- 2.2
# Very soft, low shadow just below the coloured outlines (offsets in pixels).
SHADOW <- list(sigma = 6, x_offset = 4, y_offset = 7, colour = "grey55")

# --- 4. Region numbers ---------------------------------------------------------
# eulerr's visual centre of each region; a region too thin to hold its number
# (e.g. Height only) gets it outside, joined by a short tick.
NUMBER_SIZE <- 26 / .pt
ctr <- fit_data$centers
ctr <- ctr[!is.na(ctr$quantities), ]
ext <- startsWith(ctr$kind, "exterior")
numbers <- data.frame(x = ctr$x, y = ctr$y, value = ctr$quantities)
num_ticks <- data.frame(x = numeric(0), y = numeric(0),
                        xend = numeric(0), yend = numeric(0))
for (i in which(ext)) {
  owner <- circles[circles$set == strsplit(rownames(ctr)[i], "&")[[1]][1], ]
  dir <- c(ctr$tether_x[i] - owner$x0, ctr$tether_y[i] - owner$y0)
  dir <- dir / sqrt(sum(dir^2))
  num_ticks <- rbind(num_ticks, data.frame(
    x = ctr$tether_x[i], y = ctr$tether_y[i],
    xend = ctr$tether_x[i] + 0.7 * dir[1], yend = ctr$tether_y[i] + 0.7 * dir[2]))
  numbers[i, c("x", "y")] <- c(ctr$tether_x[i] + 1.15 * dir[1],
                               ctr$tether_y[i] + 1.15 * dir[2])
}

# --- 5. External labels and leader lines -------------------------------------
LABEL_SIZE <- 24 / .pt
LEADER     <- c(0.15, 0.85)
LABEL_GAP  <- 0.15
LEADER_LW  <- 0.7
labels <- data.frame(
  set   = c("H", "W", "D"),
  text  = c("Height", "Wood\nDensity", "Diameter\n(DBH)"),
  angle = c(140, 80, -40)
)
labels <- merge(labels, circles, by = "set", sort = FALSE)
rad <- labels$angle * pi / 180
labels$x    <- labels$x0 + (labels$r + LEADER[1]) * cos(rad)
labels$y    <- labels$y0 + (labels$r + LEADER[1]) * sin(rad)
labels$xend <- labels$x0 + (labels$r + LEADER[2]) * cos(rad)
labels$yend <- labels$y0 + (labels$r + LEADER[2]) * sin(rad)
labels$tx   <- labels$x0 + (labels$r + LEADER[2] + LABEL_GAP) * cos(rad)
labels$ty   <- labels$y0 + (labels$r + LEADER[2] + LABEL_GAP) * sin(rad)
labels$hjust <- ifelse(cos(rad) > 0.3, 0, ifelse(cos(rad) < -0.3, 1, 0.5))
labels$vjust <- ifelse(sin(rad) > 0.7, 0, ifelse(sin(rad) < -0.7, 1, 0.5))

XLIM <- range(circles$x0 - circles$r, circles$x0 + circles$r) + c(-3.4, 3.6)
YLIM <- range(circles$y0 - circles$r, circles$y0 + circles$r) + c(-1.8, 2.4)

# --- 6. Circles and shadows ---------------------------------------------------
# The shadow is cast by the outlines only, so it never darkens the translucent
# overlaps; the fills and crisp outlines are drawn on top of it.
shadow_layer <- with_shadow(
  geom_circle(data = circles, aes(x0 = x0, y0 = y0, r = r, colour = col),
              fill = NA, linewidth = OUTLINE_LW),
  sigma = SHADOW$sigma, x_offset = SHADOW$x_offset, y_offset = SHADOW$y_offset,
  colour = SHADOW$colour
)
fill_layer <- geom_circle(data = circles,
                          aes(x0 = x0, y0 = y0, r = r, fill = col, alpha = alpha),
                          colour = NA)
outline_layer <- geom_circle(data = circles,
                             aes(x0 = x0, y0 = y0, r = r, colour = col),
                             fill = NA, linewidth = OUTLINE_LW)

# --- 7. Layer composition -----------------------------------------------------
p_euler <- ggplot() +
  shadow_layer +
  fill_layer +
  outline_layer +
  geom_segment(data = num_ticks, aes(x = x, y = y, xend = xend, yend = yend),
               colour = "grey20", linewidth = LEADER_LW) +
  geom_text(data = numbers, aes(x = x, y = y, label = value),
            size = NUMBER_SIZE, fontface = "bold", colour = "#000000") +
  geom_segment(data = labels,
               aes(x = x, y = y, xend = xend, yend = yend, colour = col),
               linewidth = LEADER_LW) +
  geom_text(data = labels,
            aes(x = tx, y = ty, label = text, hjust = hjust, vjust = vjust,
                colour = col),
            size = LABEL_SIZE, fontface = "bold", lineheight = 0.9) +
  scale_fill_identity() +
  scale_colour_identity() +
  scale_alpha_identity() +
  coord_fixed(xlim = XLIM, ylim = YLIM, expand = FALSE, clip = "off") +
  # --- 8. Aesthetics ---
  theme_void(base_family = "sans") +
  theme(plot.background  = element_rect(fill = "#FFFFFF", colour = NA),
        panel.background = element_rect(fill = "#FFFFFF", colour = NA))

# --- 9. Export ------------------------------------------------------------------
FIG_W <- 8
FIG_H <- 5.63
dir.create("figures", showWarnings = FALSE)
ggsave(file.path("figures", "fig-4a-euler.png"), p_euler,
       width = FIG_W, height = FIG_H, units = "in", dpi = 300,
       device = ragg::agg_png, bg = "#FFFFFF")
ggsave(file.path("figures", "fig-4a-euler.svg"), p_euler,
       width = FIG_W, height = FIG_H, units = "in",
       device = svglite::svglite, bg = "#FFFFFF")
