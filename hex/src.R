# Draws the vecvec hex sticker. Run from the package root.

# ---- Canvas and palette ------------------------------------------------------

W <- 520; H <- 600
CX <- 260; CY <- 300; R <- 292
band <- 20  # border thickness

bg <- "#1d1f45"; border <- "#121331"
# One colour per type, named by the corner it is centred on (degrees from top)
inks <- c("120" = "#ffd27a", "240" = "#85e4ff", "0" = "#ff8fc0")

# ---- Wordmark ----------------------------------------------------------------

# "vecvec" in Myriad Pro Regular at 100px, as outlines so no font is needed
wordmark <- paste0(
  "M 21.3,71.6 39.7,120 h 8.4 l 19,-48.4 h -9.2 l -9.4,27.1 c -1.6,4.5 -3,8.5 -4.1,12.5 ",
  "h -0.3 c -1,-4 -2.3,-8 -3.9,-12.5 L 30.7,71.6 Z m 92.00007,25.8 c 0.2,-1 0.3,-2.3 ",
  "0.3,-4.1 0,-8.9 -4.1,-22.8 -19.900003,-22.8 -14.1,0 -22.8,11.5 -22.8,26.1 0,14.5 ",
  "9,24.4 23.8,24.4 7.700003,0 13.100003,-1.7 16.200003,-3.1 l -1.6,-6.3 c -3.2,1.4 ",
  "-7.1,2.5 -13.400003,2.5 -8.8,0 -16.3,-4.9 -16.5,-16.7 z M 79.500067,91.1 c 0.7,-6.1 ",
  "4.5,-14.3 13.5,-14.3 9.800003,0 12.200003,8.7 12.100003,14.3 z m 77.999943,20.5 c ",
  "-2.5,1.1 -5.8,2.3 -10.8,2.3 -9.6,0 -16.8,-6.9 -16.8,-18.1 0,-10 6,-18.3 17.1,-18.3 ",
  "4.8,0 8.1,1.2 10.2,2.3 l 2,-6.7 c -2.4,-1.3 -7,-2.6 -12.2,-2.6 -15.8,0 -26,10.9 ",
  "-26,25.8 0,14.8 9.5,24.7 24.1,24.7 6.5,0 11.6,-1.7 13.9,-2.8 z m 7.59996,-40 ",
  "18.4,48.4 h 8.4 l 19,-48.4 h -9.2 l -9.4,27.1 c -1.6,4.5 -3,8.5 -4.1,12.5 h -0.3 c ",
  "-1,-4 -2.3,-8 -3.9,-12.5 l -9.5,-27.1 z m 92.00007,25.8 c 0.2,-1 0.3,-2.3 0.3,-4.1 ",
  "0,-8.9 -4.1,-22.8 -19.9,-22.8 -14.1,0 -22.8,11.5 -22.8,26.1 0,14.5 9,24.4 23.8,24.4 ",
  "7.7,0 13.1,-1.7 16.2,-3.1 l -1.6,-6.3 c -3.2,1.4 -7.1,2.5 -13.4,2.5 -8.8,0 ",
  "-16.3,-4.9 -16.5,-16.7 z m -33.8,-6.3 c 0.7,-6.1 4.5,-14.3 13.5,-14.3 9.8,0 12.2,8.7 ",
  "12.1,14.3 z m 77.99994,20.5 c -2.5,1.1 -5.8,2.3 -10.8,2.3 -9.6,0 -16.8,-6.9 ",
  "-16.8,-18.1 0,-10 6,-18.3 17.1,-18.3 4.8,0 8.1,1.2 10.2,2.3 l 2,-6.7 c -2.4,-1.3 ",
  "-7,-2.6 -12.2,-2.6 -15.8,0 -26,10.9 -26,25.8 0,14.8 9.5,24.7 24.1,24.7 6.5,0 ",
  "11.6,-1.7 13.9,-2.8 z"
)
word_box <- c(x = 21.3, y = 70.5, width = 281.7, height = 50.5)
word_width <- 262  # leaves a gap of 29 to the opening on each side

# ---- Strands -----------------------------------------------------------------

n_strands <- 9    # per colour
opening <- 160    # radius of the circle every strand touches
overrun <- 18     # length hidden under the border at each end

hexagon <- function(r) {
  a <- seq(0, 300, by = 60) * pi / 180
  sprintf("%.2f,%.2f", CX + r * sin(a), CY - r * cos(a))
}

# The chord of the visible hexagon touching the opening at `angle` from the top
strand <- function(angle) {
  a <- angle * pi / 180
  edge <- seq(30, 330, by = 60) * pi / 180
  reach <- (R * cos(pi / 6) - band - opening * cos(a - edge)) / sin(edge - a)
  along <- c(max(reach[reach < 0]) - overrun, min(reach[reach > 0]) + overrun)
  x <- CX + opening * sin(a) + along * cos(a)
  y <- CY - opening * cos(a) + along * sin(a)
  sprintf("M%.2f,%.2f %.2f,%.2f", x[1], y[1], x[2], y[2])
}

# Strands are equally spaced around the whole circle
step <- 120 / n_strands
offsets <- (seq_len(n_strands) - (n_strands + 1) / 2) * step
webs <- vapply(as.numeric(names(inks)), function(corner) {
  paste(vapply(corner + offsets, strand, character(1)), collapse = "")
}, character(1))

# ---- Glow --------------------------------------------------------------------

# Glows are stacked translucent strokes, which render the same everywhere
strand_glow <- data.frame(width = c(16, 12, 8, 5.5, 2.8), opacity = c(.05, .07, .12, .18, 1))
word_glow <- data.frame(width = c(13, 10.5, 8, 6, 4, 2), opacity = c(.05, .07, .1, .13, .18, .3))

strands <- unlist(Map(function(d, ink) {
  sprintf('<path d="%s" fill="none" stroke="%s" stroke-width="%s" opacity="%s"/>',
          d, ink, strand_glow$width, strand_glow$opacity)
}, webs, inks))

scale <- word_width / word_box[["width"]]
word <- c(
  sprintf('<g transform="translate(%.2f %.2f) scale(%.4f)">',
          CX - (word_box[["x"]] + word_box[["width"]] / 2) * scale,
          CY - (word_box[["y"]] + word_box[["height"]] / 2) * scale, scale),
  sprintf('<use href="#word" fill="none" stroke="#8fc4f2" stroke-linejoin="round" stroke-width="%s" opacity="%s"/>',
          word_glow$width, word_glow$opacity),
  '<use href="#word" fill="#fff"/></g>'
)

# ---- Sticker -----------------------------------------------------------------

outer <- hexagon(R); inner <- hexagon(R - band / cos(pi / 6))
svg <- c(
  sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %s %s" role="img" aria-label="vecvec hex sticker">', W, H),
  sprintf('<defs><clipPath id="hex"><polygon points="%s"/></clipPath><path id="word" d="%s"/></defs>',
          paste(outer, collapse = " "), wordmark),
  sprintf('<polygon points="%s" fill="%s"/>', paste(outer, collapse = " "), bg),
  '<g clip-path="url(#hex)">', strands, word, '</g>',
  sprintf('<path d="M%s Z M%s Z" fill="%s" fill-rule="evenodd"/>',
          paste(outer, collapse = " "), paste(rev(inner), collapse = " "), border),
  '</svg>'
)
writeLines(svg, "hex/vecvec.svg")
file.copy("hex/vecvec.svg", "man/figures/logo.svg", overwrite = TRUE)

# ---- Raster versions ---------------------------------------------------------

rsvg::rsvg_png("hex/vecvec.svg", "hex/vecvec.png", width = 612)
rsvg::rsvg_png("hex/vecvec.svg", "hex/vecvec-icon.png", height = 139)

# Social media preview: the sticker centred on a white square
card <- magick::image_read_svg("hex/vecvec.svg", height = 576)
card <- magick::image_background(card, "white")
card <- magick::image_extent(card, "600x600", gravity = "center", color = "white")
magick::image_write(card, "pkgdown/social-card.png")
