# This script draws man/figures/logo.png from the drawing in
# man/figures/logo-full-size-old-design.png; run from the package root. It gives
# the logo the hex of strait, unsum, roundwork, and the other packages around
# scrutiny: the same size, border width, and rounded corners.
#
# The pig is cut out of the drawing and set into the new hex, a little larger
# and centered so that it stays clear of the wider border. The clouds are
# redrawn rather than cut out: the wider border would hide most of the left one,
# and both needed new places.

sky <- "#1e5a8e"
border <- "#8b0000"
cloud <- "#f5f1ec"

drawing <- magick::image_read("man/figures/logo-full-size-old-design.png")
rgba <- as.integer(magick::image_data(drawing, "rgba"))

x <- col(rgba[,, 1])
y <- row(rgba[,, 1])
cx <- ncol(x) / 2
cy <- nrow(x) / 2

# How far a point is from the center of a hex, in units of the apothem's
# direction: the hex is every point at most its apothem away.
hex_dist <- function(x, y) {
  pmax(
    abs(x),
    abs(x / 2 + sqrt(3) / 2 * y),
    abs(-x / 2 + sqrt(3) / 2 * y)
  )
}

# The pig is everything that is not sky, inside the drawing's border and away
# from its clouds in the lower corners. Pixels that are nearly sky still belong
# to it, so its edges blend into the sky as before; its outline for the fit
# below is the pixels that visibly differ.
off_sky <- sqrt(
  (rgba[,, 1] - 30)^2 +
    (rgba[,, 2] - 90)^2 +
    (rgba[,, 3] - 142)^2
)

pig <-
  off_sky > 3 &
  rgba[,, 4] > 0 &
  hex_dist(x - cx, y - cy) < cx - 150 &
  !(x < 1100 & y > 4250) &
  !(x < 700 & y > 4100) &
  !(x > 3400 & y > 3950)

outline <- pig & off_sky > 30

# The drawing's sky has faint specks near the pig. Only the 3 pixels around the
# outline are kept, so that no speck shows on a cloud.
near_outline <- array(outline * 1, c(dim(outline), 1)) |>
  magick::image_read() |>
  magick::image_morphology("Dilate", "Disk:3") |>
  magick::image_data("gray") |>
  as.integer()

pig <- pig & near_outline[,, 1] > 0

cols <- range(x[pig])
rows <- range(y[pig])
cutout <- rgba[rows[1]:rows[2], cols[1]:cols[2], ] / 255
cutout[,, 4] <- pig[rows[1]:rows[2], cols[1]:cols[2]]
png_path <- tempfile(fileext = ".png")
magick::image_write(magick::image_read(cutout), png_path)
href <- paste0("data:image/png;base64,", base64enc::base64encode(png_path))

# The pig is centered across the hex. Up and down, its center is the height
# that the outline is least far from in the hex sense, so it can grow evenly
# toward the edges. It is drawn zoom times as large as in the drawing and
# lifted to leave room for the clouds.
ox <- x[outline]
oy <- y[outline]
center <- c(
  mean(range(ox)),
  optimize(\(p) max(hex_dist(ox - mean(range(ox)), oy - p)), range(oy))$minimum
)
zoom <- 1.1
lift <- 5
scale <- zoom * 520 / ncol(x)
left <- 260 - scale * center[1]
top <- 300 - lift - scale * center[2]

# The hex's apothem is 251.1; the border takes 8 of that, and a 10-unit margin
# keeps the pig off it.
stopifnot(
  max(hex_dist(
    left + scale * ox - 260,
    top + scale * oy - 300
  )) <=
    251.1 - 8 - 10
)

pig_svg <- sprintf(
  '<image href="%s" x="%.2f" y="%.2f" width="%.2f" height="%.2f"/>',
  href,
  left + scale * (cols[1] - 1),
  top + scale * (rows[1] - 1),
  scale * (cols[2] - cols[1] + 1),
  scale * (rows[2] - rows[1] + 1)
)

pts <- function(x, y) paste(sprintf("%.1f,%.1f", x, y), collapse = " ")

# A cloud as in the drawing: four bumps on a flat base, the largest third from
# the left. (x, y) is the left end of the base, or with flip = TRUE, which
# mirrors the cloud, the right end.
cloud_svg <- function(x, y, size = 1, flip = FALSE) {
  # The end bumps rest on the base. A polygon fills everything below the line
  # through the bumps' centers, so the valleys between bumps are closed by the
  # bumps' own round sides.
  bumps <- data.frame(
    x = c(18, 46, 86, 120),
    y = -c(18, 32, 38, 20),
    r = c(18, 24, 30, 20)
  )

  body <- pts(
    c(bumps$x[1], bumps$x, bumps$x[4]),
    c(0, bumps$y, 0)
  )

  sprintf(
    paste(
      '<g transform="translate(%g,%g) scale(%g,%g)" fill="%s">',
      '<polygon points="%s"/>%s</g>'
    ),
    x,
    y,
    if (flip) -size else size,
    size,
    cloud,
    body,
    paste(
      sprintf('<circle cx="%g" cy="%g" r="%g"/>', bumps$x, bumps$y, bumps$r),
      collapse = ""
    )
  )
}

# The left cloud's largest bump is `along` the way down the lower left edge,
# from its left corner (0) to the bottom one (1). That bump is 86 units from the
# cloud's left end; at that bump, the base lies 37.2 units below the edge.
along <- 0.5
left_cloud <- cloud_svg(8.9 + along * 251.2 - 86, 445 + along * 145 + 37.2)

# The right cloud's largest bump is `along_right` the way down the upper right
# edge, from its top corner (0) to the right one (1), and its base lies 45 units
# below the edge there, so the edge hides the bumps' tops.
along_right <- 0.65
right_cloud <- cloud_svg(
  260 + along_right * 251.1 - 86,
  10 + along_right * 145 + 45
)

hexs <- pts(
  c(260, 511.1, 511.1, 260, 8.9, 8.9),
  c(10, 155, 445, 590, 445, 155)
)

svg <- c(
  paste(
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 520 600"',
    'width="520" height="600">'
  ),
  sprintf('<clipPath id="hex"><polygon points="%s"/></clipPath>', hexs),
  '<g clip-path="url(#hex)">',
  sprintf('<rect width="520" height="600" fill="%s"/>', sky),
  right_cloud,
  left_cloud,
  pig_svg,
  "</g>",
  sprintf(
    paste(
      '<polygon points="%s" fill="none" stroke="%s" stroke-width="16"',
      'stroke-linejoin="round"/>'
    ),
    hexs,
    border
  ),
  "</svg>"
)

# Write logo to disk: logo.png at the size of usethis::use_logo(), which ships
# with the package, and logo-large.png for print, which .Rbuildignore keeps out
svg_path <- tempfile(fileext = ".svg")
writeLines(svg, svg_path)
rsvg::rsvg_png(svg_path, "man/figures/logo.png", width = 240)
rsvg::rsvg_png(svg_path, "man/figures/logo-large.png", width = 1040)
