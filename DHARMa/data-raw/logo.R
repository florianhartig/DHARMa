# Hexagonal logo of the package
#
# Writes data-raw/logo.svg, the master of man/figures/logo.png (README, help
# page of the package, website). The letter D is a window onto a landscape: the
# hills are the 0.25, 0.5 and 0.75 quantile lines and the dots are some of the
# DHARMa residuals of a model that misses a wave-shaped effect; the sky and the
# green hill behind are only decoration.
#
# Run from the package folder (DHARMa/) with the development version loaded,
# e.g. pkgload::load_all("."); last run with R 4.6.2 and DHARMa 0.6.0. Fixed
# seeds; needs the packages systemfonts and rmarkdown. data-raw/ is excluded from
# the package build.
#
# Font: Raleway Bold, Copyright 2010 The Raleway Project Authors, SIL Open Font
# License 1.1 (https://github.com/google/fonts/tree/main/ofl/raleway), taken from
# the installed package rmarkdown. The text is converted to paths, so that the
# SVG needs no font.
#
# The PNG was made from the SVG with a Chromium-based browser (Edge or Chrome):
#   msedge --headless --disable-gpu --window-size=240,277 --force-device-scale-factor=2
#     --default-background-color=00000000 --screenshot=<path>/man/figures/logo.png
#     file:///<path>/data-raw/logo.svg
# and compressed losslessly as described in helpFigures.R.

width = 866 # hexagon with the point at the top, ratio of hex stickers (43.9 x 50.8 mm)
height = 1000
paper = "#F4EAD5"
ink = "#2D3A3A"
sky = c("#5B8E7D", "#BCD4B5")
greenHill = "#8CB369"
hills = c("#D97B4F", "#A8433F", "#5E2B3A")

coord = function(x) formatC(x, format = "f", digits = 1, drop0trailing = TRUE)
line = function(x, y) paste0("M", paste(coord(x), coord(y), collapse = "L"))
fill = function(d, col) sprintf('<path d="%s" fill="%s"/>', d, col)
hexagon = function(scale) {
  a = pi / 2 + 0:5 * pi / 3
  paste0(line(width / 2 + scale * height / 2 * cos(a), height / 2 - scale * height / 2 * sin(a)), "Z")
}

# residuals and quantile lines of a straight line fitted to a wave
set.seed(4)
x = runif(250, -1, 1)
y = x - 0.27 * cos(2 * pi * x) + 0.16 * sin(4 * x + 0.5) + rnorm(250, sd = 0.7)
fit = lm(y ~ x)
res = simulateResiduals(fit, n = 500, seed = 5)
pred = testQuantiles(res, plot = FALSE)$predictions
grid = seq(0, width, 6)
toX = function(x) 44 + 778 * x
toY = function(residual) 680 - 235 * residual
quantileLine = lapply(c(6, 4, 2), function(k) toY(approx(toX(pred$pred), pred[[k]], grid, rule = 2)$y))
dots = data.frame(x = toX(rank(fitted(fit)) / 250), y = toY(res$scaledResiduals))
set.seed(3)
dots = dots[sample(250, 75), ] # only those inside the D are visible

# green hill: sum of three sine curves
u = grid - 143
ridge = 506 - 64 * (0.6 * sin(u / 95 + 1.7) + 0.35 * sin(u / 41 + 3.9) + 0.18 * sin(u / 17 + 6.8))

# name as outlines, 400 wide
font = system.file("rmd/h/bootstrap/css/fonts/RalewayBold.ttf", package = "rmarkdown", mustWork = TRUE)
shape = systemfonts::shape_string("DHARMa", path = font, size = 200, res = 72)$shape
g = systemfonts::glyph_outline(shape$index, path = font, size = 200, tolerance = 0.1)
g$x = g$x + shape$x_offset[g$glyph]
k = 400 / diff(range(g$x))
g$x = (g$x - mean(range(g$x))) * k + width / 2
g$y = 828 - g$y * k
name = paste0(vapply(split(g, list(g$contour, g$glyph), drop = TRUE), function(p) line(p$x, p$y), ""), "Z", collapse = "")
letterD = "M240 175H410A260 260 0 0 1 410 695H240Z"

area = function(y, col) fill(paste0(line(c(0, grid, width), c(height, y, height)), "Z"), col)
svg = c('<svg xmlns="http://www.w3.org/2000/svg" width="240" height="277" viewBox="0 0 866 1000">',
  "<title>DHARMa</title>",
  '<defs><linearGradient id="sky" x1="0" y1="0" x2="0" y2="0.67">',
  sprintf('<stop offset="%d" stop-color="%s"/>', 0:1, sky), "</linearGradient>",
  sprintf('<clipPath id="window"><path d="%s"/></clipPath></defs>', letterD),
  fill(hexagon(1), ink),
  fill(hexagon(0.954), paper),
  '<g clip-path="url(#window)">', '<rect width="866" height="1000" fill="url(#sky)"/>',
  area(ridge, greenHill),
  vapply(1:3, function(i) paste0(area(quantileLine[[i]], hills[i]),
    sprintf('<path d="%s" fill="none" stroke="%s" stroke-width="6"/>', line(grid, quantileLine[[i]]), paper)), ""),
  sprintf('<circle cx="%s" cy="%s" r="7.5" fill="%s"/>', coord(dots$x), coord(dots$y), paper),
  "</g>",
  sprintf('<path d="%s" fill="none" stroke="%s" stroke-width="20" stroke-linejoin="round"/>', letterD, ink),
  sprintf('<path d="%s" fill="%s" fill-rule="evenodd"/>', name, ink),
  "</svg>")
writeLines(svg, "data-raw/logo.svg")
