# =============================================================================
# make_logo.R - draw the hexagon logo of the package
# =============================================================================
# Created: 2026-12-09
# Author:  Lukas Bierhoff
#
# Draw the logo again (from the package folder):
#   Rscript dev/make_logo.R            (saves man/figures/logo.png)
#   Rscript dev/make_logo.R <file.png> [height]
#                                      (saves it somewhere else, e.g. for
#                                      trials; height in pixels, default 900)
#
# What is inside: draws the logo with R's own grid package (no extra
# packages; needs R 4.2 or newer for the colour gradients and the clipping)
# and saves it as man/figures/logo.png, the place R packages usually keep
# their logo. The main README shows it next to the title.
# The picture: an owl (the observer) in front of a full moon in a night
# sky, perched on a trace plot of four parallel MCMC chains; the package
# name below. The font (Georgia) comes from the computer that draws the
# logo; on a computer without it R uses a standard font instead.
# To change the look, change the settings below and run the script again.
# =============================================================================

library(grid)

# ---- settings ---------------------------------------------------------------
# out:        where the picture is saved (first argument, if given)
# height:     height of the picture in pixels (the width follows from it;
#             second argument, if given)
# lw:         line widths are given for a height of 900 and scaled by lw
# sky_*:      colours of the night sky, in the middle and at the edge
# ground_*:   colours of the ground below the chains, top and bottom
# gold:       border, eyes, beak, feet and "observer"
# gold_dark:  thin line on the inside of the gold border
# moon_*:     colours of the moon, in the middle and at the edge
# owl_*:      the owl: body, wings, face discs and belly, feather lines
# star:       colour of the sparkles
# chains:     one colour per chain of the trace plot
# text_light: colour of "parallel"
# font:       font of the name
args        <- commandArgs(trailingOnly = TRUE)
out         <- if (length(args)) args[1] else file.path("man", "figures", "logo.png")
height      <- if (length(args) > 1) as.numeric(args[2]) else 900
lw          <- height / 900
sky_mid     <- "#4A2F7A"
sky_edge    <- "#140C2B"
ground_top  <- "#1E1240"
ground_bot  <- "#120A26"
gold        <- "#F5B841"
gold_dark   <- "#C98E22"
moon_mid    <- "#FFF6DF"
moon_edge   <- "#F0CF8E"
owl_body    <- "#1B1033"
owl_wing    <- "#251640"
owl_face    <- "#3A2563"
owl_line    <- "#4E3580"
star        <- "#FFF1C9"
chains      <- c("#FF6B8B", "#F5B841", "#8FD3FF", "#C9A7FF")
text_light  <- "#EDE4FF"
font        <- "Georgia"

# ---- helpers ----------------------------------------------------------------
# The drawing uses coordinates from -1 to 1 in height and -sqrt(3)/2 to
# sqrt(3)/2 in width (a hexagon of r = 1 fills the picture exactly).
# X(x), Y(y): turn these coordinates into grid's npc units (0 to 1).
X <- function(x) unit((x + sqrt(3) / 2) / sqrt(3), "npc")
Y <- function(y) unit((y + 1) / 2, "npc")

# hexagon(r): corners of a hexagon with a point at the top and the bottom,
# centred at (0, 0), r = distance from the centre to a corner.
hexagon <- function(r) {
  a <- (90 + 60 * 0:5) * pi / 180
  list(x = r * cos(a), y = r * sin(a))
}
# poly(p, ...): a filled polygon grob from a list with x and y
poly <- function(p, ...) polygonGrob(X(p$x), Y(p$y), gp = gpar(...))
# circle(x, y, r, ...): a circle; r is given in height units
circle <- function(x, y, r, ...) circleGrob(X(x), Y(y), unit(r / 2, "npc"), gp = gpar(...))
# sparkle(x, y, r): a four-pointed star, r from the centre to a point
sparkle <- function(x, y, r) {
  a <- seq(90, 405, by = 45) * pi / 180
  d <- rep(c(r, 0.28 * r), 4)
  polygonGrob(X(x + d * cos(a)), Y(y + d * sin(a)), gp = gpar(fill = star, col = NA))
}

# ---- the chains (computed first: the owl's feet stand on them) -------------
# four smooth random walks around the same value, as chains look once they
# agree; spline() makes them pass smoothly through their points.
# set.seed: the same picture every time.
set.seed(11)
n  <- 35
tx <- seq(-0.95, 0.95, length.out = n)
cy <- -0.215                                    # middle of the chains
trace <- lapply(seq_along(chains), function(k) {
  e <- stats::filter(rnorm(n, 0, 0.012), 0.85, method = "recursive")
  spline(tx, cy + as.numeric(e), n = 400)
})
# top_at(x): height of the highest chain at x (where a foot can grip)
top_at <- function(x) max(sapply(trace, function(t) approx(t$x, t$y, x)$y))

# ---- drawing ----------------------------------------------------------------
dir.create(dirname(out), showWarnings = FALSE, recursive = TRUE)
png(out, width = round(height * sqrt(3) / 2), height = height,
    bg = "transparent", type = "cairo")
grid.newpage()
pushViewport(viewport())

# 1. the gold border: the full hexagon in gold
grid.draw(poly(hexagon(1), fill = gold, col = NA))

# 2. everything else is clipped to the inner hexagon (the sky)
inner <- hexagon(0.95)
pushViewport(viewport(clip = poly(inner)))

# the night sky: dark violet, lighter behind the moon
grid.draw(poly(inner, col = NA,
               fill = radialGradient(c(sky_mid, sky_edge),
                                     cx1 = 0.5, cy1 = 0.64, r1 = 0,
                                     cx2 = 0.5, cy2 = 0.64, r2 = 0.75)))

# sparkles: a few four-pointed stars
grid.draw(sparkle(-0.55, 0.45, 0.030))
grid.draw(sparkle( 0.56, 0.55, 0.026))
grid.draw(sparkle(-0.24, 0.68, 0.022))
grid.draw(sparkle( 0.45, 0.20, 0.018))

# the moon: a soft glow, the moon itself and a few soft craters
mx <- 0; my <- 0.28
grid.draw(circle(mx, my, 0.60, col = NA,
                 fill = radialGradient(c(adjustcolor(moon_edge, 0.30),
                                         adjustcolor(moon_edge, 0)),
                                       r1 = 0.3, r2 = 0.5)))
grid.draw(circle(mx, my, 0.45, col = NA,
                 fill = radialGradient(c(moon_mid, moon_edge),
                                       cx1 = 0.42, cy1 = 0.6, r1 = 0,
                                       cx2 = 0.5, cy2 = 0.5, r2 = 0.6)))
grid.draw(circle(c(0.27, 0.31, -0.30), c(0.47, 0.17, 0.36), c(0.06, 0.04, 0.035),
                 fill = adjustcolor(moon_edge, 0.35), col = NA))

# the ground: from the middle of the chains down to the bottom, darker
# towards the bottom
mean_y <- rowMeans(sapply(trace, `[[`, "y"))
gx <- c(trace[[1]]$x, 1, -1)
gy <- c(mean_y, -1, -1)
grid.polygon(X(gx), Y(gy),
             gp = gpar(col = NA, fill = linearGradient(c(ground_top, ground_bot),
                                                       x1 = 0.5, y1 = 1, x2 = 0.5, y2 = 0)))

# the trace plot
for (k in seq_along(chains)) {
  grid.lines(X(trace[[k]]$x), Y(trace[[k]]$y),
             gp = gpar(col = chains[k], lwd = 4 * lw, linejoin = "round", lineend = "round"))
}

# the owl, drawn in its own coordinates: (0, 0) is between its feet, it is
# about 0.5 wide and 0.7 high; ox0, oy0 place it (its feet on the highest
# chain), sc sizes it
fx  <- 0.075                                    # feet at -fx and fx
ox0 <- 0; oy0 <- max(top_at(-fx), top_at(fx)) + 0.012; sc <- 1.0
OX <- function(x) X(ox0 + sc * x)
OY <- function(y) Y(oy0 + sc * y)
oc <- function(x, y, r, ...) circleGrob(OX(x), OY(y), unit(sc * r / 2, "npc"), gp = gpar(...))

# body and head as one smooth egg-shaped outline; shape 0 gives the sharp
# ear tips
bx <- c(0, 0.15, 0.25, 0.235, 0.20, 0.215, 0.19, 0.12, 0.06, 0,
        -0.06, -0.12, -0.19, -0.215, -0.20, -0.235, -0.25, -0.15)
by <- c(0, 0.01, 0.18, 0.32, 0.42, 0.55, 0.69, 0.62, 0.605, 0.61,
        0.605, 0.62, 0.69, 0.55, 0.42, 0.32, 0.18, 0.01)
bs <- c(1, 1, 1, 1, 1, 0.8, 0, 0.8, 1, 1, 1, 0.8, 0, 0.8, 1, 1, 1, 1)
grid.xspline(OX(bx), OY(by), shape = bs, open = FALSE,
             gp = gpar(fill = owl_body, col = NA))

# the belly: a lighter oval with three rows of small feather arcs
grid.xspline(OX(c(0, 0.11, 0.135, 0.10, 0, -0.10, -0.135, -0.11)),
             OY(c(0.03, 0.08, 0.20, 0.33, 0.36, 0.33, 0.20, 0.08)),
             shape = 1, open = FALSE, gp = gpar(fill = owl_face, col = NA))
for (row in 0:2) {
  xs <- if (row %% 2) c(-0.04, 0.04) else c(-0.075, 0, 0.075)
  for (x0 in xs) {
    grid.xspline(OX(x0 + c(-0.026, 0, 0.026)), OY(0.28 - row * 0.07 + c(0.012, -0.012, 0.012)),
                 shape = 1, open = TRUE,
                 gp = gpar(col = owl_line, lwd = 3.5 * lw, lineend = "round"))
  }
}

# the wings: a teardrop on each side from the shoulder to the tip, inside
# the outline and over the edge of the belly
for (s in c(-1, 1)) {
  grid.xspline(OX(s * c(0.20, 0.245, 0.215, 0.11, 0.135, 0.165)),
               OY(c(0.42, 0.25, 0.09, 0.00, 0.15, 0.30)),
               shape = c(0, 1, 1, 0, 1, 1), open = FALSE,
               gp = gpar(fill = owl_wing, col = NA))
}

# the face: two overlapping discs around the eyes and a small V-shaped brow
grid.draw(oc(c(-0.085, 0.085), c(0.485, 0.485), 0.105, fill = owl_face, col = NA))
grid.lines(OX(c(-0.06, 0, 0.06)), OY(c(0.56, 0.53, 0.56)),
           gp = gpar(col = owl_body, lwd = 5 * lw, linejoin = "round", lineend = "round"))
# the eyes: gold with a glow, pupils and a small light spot
for (s in c(-1, 1)) {
  grid.draw(oc(s * 0.085, 0.485, 0.066, col = NA,
               fill = radialGradient(c("#FFE6A3", gold, "#C47F12"),
                                     stops = c(0, 0.55, 1))))
  grid.draw(oc(s * 0.085, 0.485, 0.031, fill = owl_body, col = NA))
  grid.draw(oc(s * 0.085 + 0.016, 0.502, 0.010, fill = "#FFFFFF", col = NA))
}
# the beak
grid.polygon(OX(c(-0.022, 0.022, 0)), OY(c(0.43, 0.43, 0.375)),
             gp = gpar(fill = gold, col = NA))

popViewport()   # end of the clipping

# the feet: three round gold toes each, resting on the highest chain, with
# a tiny dark claw under each toe (drawn in the picture's coordinates, at
# that chain's height ft)
for (s in c(-1, 1)) {
  ft <- top_at(s * fx)
  tx0 <- s * fx + c(-0.021, 0, 0.021)
  for (x0 in tx0) {
    grid.lines(X(c(x0, x0 + s * 0.004)), Y(c(ft - 0.004, ft - 0.018)),
               gp = gpar(col = gold_dark, lwd = 2.5 * lw, lineend = "round"))
  }
  grid.draw(circle(tx0, ft + 0.008, 0.0135, fill = gold, col = NA))
}

# a thin darker line on the inside of the gold border
grid.draw(poly(inner, fill = NA, col = gold_dark, lwd = 3 * lw))

# 3. the name: both halves in bold italic, "parallel" light and "observer"
# gold, together as wide as tw, centred at the height ny
ny <- -0.455
tw <- 1.20
face <- "bold.italic"
measure <- function(label) {
  convertWidth(grobWidth(textGrob(label, gp = gpar(fontfamily = font, fontface = face,
                                                    fontsize = 100))), "npc", valueOnly = TRUE)
}
w1 <- measure("parallel"); w2 <- measure("observer")
scale <- (tw / sqrt(3)) / (w1 + w2)            # tw in npc of the width
left  <- 0.5 - (w1 + w2) * scale / 2
grid.text("parallel", x = unit(left, "npc"), y = Y(ny), just = c("left", "centre"),
          gp = gpar(fontfamily = font, fontface = face, fontsize = 100 * scale,
                    col = text_light))
grid.text("observer", x = unit(left + w1 * scale, "npc"), y = Y(ny), just = c("left", "centre"),
          gp = gpar(fontfamily = font, fontface = face, fontsize = 100 * scale,
                    col = gold))

popViewport()
invisible(dev.off())
cat("Saved", out, "\n")
