# This script draws man/figures/logo.png; run from the package root. The text is
# set in Space Grotesk SemiBold, an open font. Before drawing, install Space
# Grotesk.
#
# A single case: SCED is for single case experimental designs, so the hex is
# itself one briefcase, seen from the front. The whole sticker is its leather,
# with the lid above the seam and the body below it, a handle, two brass locks,
# and a line of stitching that follows the edge of the hex. Nothing else is in
# the picture, because there is only the one case.

family <- "Space Grotesk"

# rsvg falls back to another font without a word, so check that it finds this
# one: a sample must look different from the same sample in a made-up font
sample_in <- function(family) {
  svg <- sprintf(
    paste(
      '<svg xmlns="http://www.w3.org/2000/svg" width="600" height="120">',
      '<text x="5" y="80" font-size="60" font-family="\'%s\'">Hamburg</text>',
      "</svg>"
    ),
    family
  )
  rsvg::rsvg(charToRaw(svg))
}
stopifnot(
  "rsvg can't find the font" =
    !identical(sample_in(family), sample_in("No Such Font"))
)

lid <- "#a85c34"
body <- "#96502c"
border <- "#5f2f18" # also the seam, the handle and the keyholes
brass <- "#f0c45a"
thread <- "#f0d2a8"
ink <- "#f5f3ee"

pts <- function(x, y) paste(sprintf("%.1f,%.1f", x, y), collapse = " ")
hex_x <- c(260, 520, 520, 260, 0, 0)
hex_y <- c(0, 150, 450, 600, 450, 150)
hexs <- pts(hex_x, hex_y)

rect <- function(x, y, width, height, fill, rx = 0) {
  sprintf(
    '<rect x="%g" y="%g" width="%g" height="%g" rx="%g" fill="%s"/>',
    x, y, width, height, rx, fill
  )
}

# The stitching is a smaller hex inside the border. Each side is a line of its
# own, with a whole number of stitches and half a gap at either end, so that all
# six corners look the same.
inset <- 0.84
stitch_x <- 260 + inset * (hex_x - 260)
stitch_y <- 300 + inset * (hex_y - 300)
to <- c(2:6, 1)
side <- sqrt((stitch_x[to] - stitch_x)^2 + (stitch_y[to] - stitch_y)^2)
n_stitches <- 10
stitch <- 0.58 * side / n_stitches
gap <- 0.42 * side / n_stitches
stitching <- sprintf(
  paste(
    '<line x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f" stroke="%s"',
    'stroke-width="5.5" stroke-linecap="round"',
    'stroke-dasharray="%.3f %.3f" stroke-dashoffset="%.3f"/>'
  ),
  stitch_x, stitch_y, stitch_x[to], stitch_y[to], thread,
  stitch, gap, -gap / 2
)

# The seam where the lid closes on the body
seam <- 260

content <- c(
  rect(0, 0, 520, seam, lid),
  rect(0, seam - 6, 520, 12, border),
  stitching,
  # the handle, held to the lid by two brass mounts
  sprintf(
    paste(
      '<path d="M 180 222 V 162 Q 180 138 204 138 H 316 Q 340 138 340 162',
      'V 222" fill="none" stroke="%s" stroke-width="24"/>'
    ),
    border
  ),
  rect(c(160, 320), 204, 40, 34, brass, 7),
  # the two locks, which lie across the seam, and their keyholes
  rect(c(76, 392), 228, 52, 66, brass, 9),
  rect(c(95, 411), 261, 14, 21, border, 5),
  # the name, stamped on the body
  sprintf(
    paste(
      '<text x="260" y="%.1f" text-anchor="middle"',
      'font-family="\'%s\'" font-weight="600" letter-spacing="2"',
      'font-size="116" fill="%s">sced</text>'
    ),
    388 + 0.25 * 116,
    family,
    ink
  )
)

svg <- c(
  paste(
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 520 600"',
    'width="520" height="600">'
  ),
  "<defs>",
  sprintf('<clipPath id="hex"><polygon points="%s"/></clipPath>', hexs),
  "</defs>",
  '<g clip-path="url(#hex)">',
  sprintf('<rect width="520" height="600" fill="%s"/>', body),
  content,
  # the clip hides the outer half of the stroke and keeps the corners sharp
  sprintf(
    '<polygon points="%s" fill="none" stroke="%s" stroke-width="42"/>',
    hexs,
    border
  ),
  "</g>",
  "</svg>"
)

# Write logo to disk: logo.png at the size of usethis::use_logo(), which ships
# with the package, and logo-large.png for print, which .Rbuildignore keeps out
svg_path <- tempfile(fileext = ".svg")
writeLines(svg, svg_path)
rsvg::rsvg_png(svg_path, "man/figures/logo.png", width = 240)
rsvg::rsvg_png(svg_path, "man/figures/logo-large.png", width = 1040)
