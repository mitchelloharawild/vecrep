# Draws the vecrep hex sticker. Run from the package root.

out_file <- "hex/vecrep.svg"

# ---- Canvas and palette ------------------------------------------------------

W <- 520; H <- 600
CX <- 260; CY <- 300; R <- 292
band <- 20  # border thickness, as fable: 4% of the hex's width

pal <- list(
  bg = "#2b2238", border = "#1a1424", ink = "#f5ede0",
  wood_dark = "#8a5a3b", wood = "#c98a4b", wood_hi = "#e0a468",
  wood_shine = "#e8b57d", wood_top = "#a86f45", pad = "#3d3150"
)

# The vector being replicated: one colour per pair of letters
inks <- c(ve = "#ef6f5e", cr = "#f0b54a", ep = "#58c1b2")

mix <- function(a, b, t) {
  m <- grDevices::col2rgb(a) * (1 - t) + as.vector(grDevices::col2rgb(b)) * t
  grDevices::rgb(m[1, ], m[2, ], m[3, ], maxColorValue = 255)
}
ghost_inks <- setNames(mix(inks, pal$bg, .5), names(inks))

# ---- Wordmark ----------------------------------------------------------------

# "vecrep" in Lexend SemiBold at 66px, one outline per letter with overlaps
# removed, so no font is needed and outlines never show inner contours.
# Baseline at y = 72; the word starts at x = 0 and is 225 px wide. (cx, cy) is
# the centre of each letter, and pair names the ink it takes.
word_width <- 225.06
seg_width <- c(ve = 78.54, cr = 64.68, ep = 81.84)
letters <- list(
  list(pair = "ve", cx = 19.60, cy = 54.54, d = paste0(
    "M 0.99 37.09 L 15.64 72 L 22.84 72 L 38.21 37.09 L 28.18 37.09 L 19.59 60.36 L ",
    "11.29 37.09 L 0.99 37.09 z"
  )),
  list(pair = "ve", cx = 59.01, cy = 54.51, d = paste0(
    "M 59.73 36.36 C 57.18 36.36 54.8 36.82 52.6 37.75 C 50.45 38.63 48.58 39.9 46.99 ",
    "41.57 C 45.41 43.2 44.18 45.14 43.3 47.38 C 42.42 49.63 41.98 52.09 41.98 54.77 ",
    "C 41.98 58.25 42.77 61.33 44.35 64.01 C 45.94 66.7 48.14 68.81 50.95 70.35 C ",
    "53.77 71.89 57.07 72.66 60.85 72.66 C 62.44 72.66 64.04 72.46 65.67 72.07 C 67.3 ",
    "71.67 68.88 71.1 70.42 70.35 C 71.96 69.56 73.37 68.59 74.65 67.45 L 70.16 61.18 ",
    "C 68.71 62.36 67.34 63.2 66.07 63.68 C 64.79 64.17 63.38 64.41 61.84 64.41 C ",
    "59.6 64.41 57.64 63.99 55.97 63.16 C 54.34 62.28 53.06 61.07 52.14 59.53 C 51.64 ",
    "58.65 51.28 57.68 51.07 56.62 L 75.97 56.62 L 76.03 53.72 C 76.12 51.21 75.77 ",
    "48.9 74.98 46.79 C 74.18 44.68 73.04 42.85 71.54 41.31 C 70.09 39.73 68.35 38.52 ",
    "66.33 37.68 C 64.31 36.8 62.11 36.36 59.73 36.36 z M 59.86 44.35 C 61.18 44.35 ",
    "62.37 44.61 63.43 45.14 C 64.48 45.67 65.34 46.41 66 47.38 C 66.7 48.35 67.1 ",
    "49.43 67.19 50.62 L 67.19 50.88 L 51.15 50.88 C 51.32 50.12 51.56 49.41 51.88 ",
    "48.77 C 52.58 47.32 53.59 46.22 54.91 45.47 C 56.28 44.72 57.93 44.35 59.86 ",
    "44.35 z"
  )),
  list(pair = "cr", cx = 96.99, cy = 54.51, d = paste0(
    "M 98.41 36.36 C 95.06 36.36 92.07 37.15 89.43 38.74 C 86.79 40.32 84.7 42.5 ",
    "83.16 45.27 C 81.66 48 80.92 51.08 80.92 54.51 C 80.92 57.99 81.66 61.09 83.16 ",
    "63.82 C 84.7 66.54 86.79 68.7 89.43 70.28 C 92.07 71.87 95.06 72.66 98.41 72.66 ",
    "C 101.35 72.66 104.15 72.09 106.79 70.94 C 109.43 69.76 111.5 68.22 112.99 66.32 ",
    "L 107.91 60.12 C 107.16 61.04 106.33 61.84 105.4 62.5 C 104.52 63.16 103.58 ",
    "63.66 102.56 64.01 C 101.55 64.32 100.47 64.48 99.33 64.48 C 97.57 64.48 95.99 ",
    "64.04 94.58 63.16 C 93.17 62.23 92.05 61.04 91.21 59.59 C 90.42 58.1 90.02 56.4 ",
    "90.02 54.51 C 90.02 52.57 90.42 50.86 91.21 49.36 C 92 47.87 93.08 46.7 94.45 ",
    "45.86 C 95.85 44.98 97.46 44.54 99.26 44.54 C 100.41 44.54 101.51 44.74 102.56 ",
    "45.14 C 103.66 45.53 104.68 46.08 105.6 46.79 C 106.52 47.45 107.29 48.2 107.91 ",
    "49.03 L 113.06 42.83 C 111.61 40.8 109.58 39.22 106.99 38.08 C 104.39 36.93 ",
    "101.53 36.36 98.41 36.36 z"
  )),
  list(pair = "cr", cx = 130.65, cy = 54.18, d = paste0(
    "M 138.47 36.36 C 136.71 36.36 135.01 36.78 133.39 37.61 C 131.8 38.45 130.42 ",
    "39.62 129.23 41.11 C 128.8 41.63 128.42 42.18 128.07 42.75 L 127.91 37.09 L ",
    "118.87 37.09 L 118.87 72 L 128.3 72 L 128.3 53.92 C 128.3 52.82 128.48 51.8 ",
    "128.83 50.88 C 129.23 49.96 129.76 49.16 130.42 48.5 C 131.08 47.8 131.85 47.27 ",
    "132.73 46.92 C 133.65 46.52 134.64 46.33 135.7 46.33 C 136.49 46.33 137.26 46.44 ",
    "138.01 46.66 C 138.75 46.83 139.39 47.05 139.92 47.32 L 142.43 37.02 C 141.94 ",
    "36.84 141.35 36.69 140.65 36.56 C 139.94 36.43 139.22 36.36 138.47 36.36 z"
  )),
  list(pair = "ep", cx = 162.63, cy = 54.51, d = paste0(
    "M 163.35 36.36 C 160.8 36.36 158.42 36.82 156.22 37.75 C 154.07 38.63 152.2 39.9 ",
    "150.61 41.57 C 149.03 43.2 147.8 45.14 146.92 47.38 C 146.04 49.63 145.6 52.09 ",
    "145.6 54.77 C 145.6 58.25 146.39 61.33 147.97 64.01 C 149.56 66.7 151.76 68.81 ",
    "154.57 70.35 C 157.39 71.89 160.69 72.66 164.47 72.66 C 166.06 72.66 167.66 ",
    "72.46 169.29 72.07 C 170.92 71.67 172.5 71.1 174.04 70.35 C 175.58 69.56 176.99 ",
    "68.59 178.27 67.45 L 173.78 61.18 C 172.33 62.36 170.96 63.2 169.69 63.68 C ",
    "168.41 64.17 167 64.41 165.46 64.41 C 163.22 64.41 161.26 63.99 159.59 63.16 C ",
    "157.96 62.28 156.68 61.07 155.76 59.53 C 155.26 58.65 154.9 57.68 154.69 56.62 L ",
    "179.59 56.62 L 179.65 53.72 C 179.74 51.21 179.39 48.9 178.6 46.79 C 177.8 44.68 ",
    "176.66 42.85 175.16 41.31 C 173.71 39.73 171.97 38.52 169.95 37.68 C 167.93 36.8 ",
    "165.73 36.36 163.35 36.36 z M 163.48 44.35 C 164.8 44.35 165.99 44.61 167.05 ",
    "45.14 C 168.1 45.67 168.96 46.41 169.62 47.38 C 170.32 48.35 170.72 49.43 170.81 ",
    "50.62 L 170.81 50.88 L 154.77 50.88 C 154.94 50.12 155.18 49.41 155.5 48.77 C ",
    "156.2 47.32 157.21 46.22 158.53 45.47 C 159.9 44.72 161.55 44.35 163.48 44.35 z"
  )),
  list(pair = "ep", cx = 204.76, cy = 61.47, d = paste0(
    "M 206.91 36.43 C 204.93 36.43 203.04 36.8 201.23 37.55 C 199.43 38.3 197.91 ",
    "39.26 196.68 40.45 C 196.44 40.69 196.23 40.93 196.03 41.17 L 195.89 37.09 L ",
    "186.85 37.09 L 186.85 86.52 L 196.28 86.52 L 196.28 68.17 C 196.35 68.24 196.42 ",
    "68.3 196.48 68.37 C 197.76 69.65 199.3 70.68 201.1 71.47 C 202.95 72.22 204.89 ",
    "72.59 206.91 72.59 C 209.95 72.59 212.65 71.82 215.03 70.28 C 217.4 68.7 219.27 ",
    "66.54 220.64 63.82 C 222 61.09 222.68 57.99 222.68 54.51 C 222.68 50.99 221.98 ",
    "47.89 220.57 45.2 C 219.21 42.48 217.34 40.34 214.96 38.8 C 212.63 37.22 209.95 ",
    "36.43 206.91 36.43 z M 204.8 44.54 C 206.56 44.54 208.08 44.96 209.35 45.8 C ",
    "210.67 46.63 211.71 47.8 212.45 49.3 C 213.2 50.79 213.58 52.53 213.58 54.51 C ",
    "213.58 56.49 213.2 58.25 212.45 59.79 C 211.71 61.29 210.67 62.45 209.35 63.29 C ",
    "208.03 64.12 206.51 64.54 204.8 64.54 C 203.04 64.54 201.5 64.12 200.18 63.29 C ",
    "198.86 62.45 197.82 61.29 197.08 59.79 C 196.33 58.25 195.95 56.49 195.95 54.51 ",
    "C 195.95 52.53 196.33 50.79 197.08 49.3 C 197.82 47.76 198.86 46.59 200.18 45.8 ",
    "C 201.5 44.96 203.04 44.54 204.8 44.54 z"
  ))
)

# ---- SVG helpers -------------------------------------------------------------

fmt <- function(v) sub("\\.?0+$", "", sprintf("%.2f", v))
pts <- function(x, y) paste0(fmt(x), ",", fmt(y), collapse = " ")
hexagon <- function(r = R) {
  a <- seq(0, 300, by = 60) * pi / 180
  list(x = CX + r * sin(a), y = CY - r * cos(a))
}
rect <- function(x, y, w, h, fill, rx = 0) {
  sprintf('<rect x="%s" y="%s" width="%s" height="%s" rx="%s" fill="%s"/>',
          fmt(x), fmt(y), fmt(w), fmt(h), fmt(rx), fill)
}
line <- function(x, y0, y1, opacity) {
  sprintf('<path d="M%s,%s L%s,%s" stroke="%s" stroke-width="4" stroke-linecap="round" opacity="%s"/>',
          fmt(x), fmt(y0), fmt(x), fmt(y1), pal$ink, opacity)
}

# ---- Prints ------------------------------------------------------------------

# The fresh print is filled; earlier prints are outlines, each letter shrunk a
# little about its centre so the outline matches the fresh print's size.
outline_width <- 2
shrink <- .96
print_word <- function(cx, y, fresh) {
  body <- vapply(seq_along(letters), function(i) {
    l <- letters[[i]]
    if (fresh) {
      sprintf('<use href="#l%s" fill="%s"/>', i, inks[[l$pair]])
    } else {
      sprintf(paste0('<use href="#l%s" fill="none" stroke="%s" stroke-width="%s" stroke-linejoin="round" ',
                     'transform="translate(%s %s) scale(%s) translate(%s %s)"/>'),
              i, ghost_inks[[l$pair]], fmt(outline_width / shrink),
              fmt(l$cx), fmt(l$cy), shrink, fmt(-l$cx), fmt(-l$cy))
    }
  }, character(1))
  sprintf('<g transform="translate(%s %s)">%s</g>',
          fmt(cx - word_width / 2), fmt(y - 72), paste(body, collapse = ""))
}

# ---- Stamp -------------------------------------------------------------------

# A long stamp whose rubber face lies on y = face and is split to match the
# letters it printed, with the handle rising away from the print.
stamp <- function(face) {
  m <- word_width + 26
  seg_x <- -word_width / 2 + c(0, cumsum(seg_width)[-3])
  c(
    sprintf('<ellipse cx="0" cy="%s" rx="46" ry="32" fill="%s"/>', fmt(face - 150), pal$wood_dark),
    sprintf('<ellipse cx="0" cy="%s" rx="42" ry="27" fill="%s"/>', fmt(face - 154), pal$wood),
    sprintf('<path d="M-26,%s Q-13,%s 7,%s" stroke="%s" stroke-width="6" stroke-linecap="round" fill="none"/>',
            fmt(face - 171), fmt(face - 180), fmt(face - 179), pal$wood_shine),
    rect(-16, face - 124, 32, 64, pal$wood),
    rect(-16, face - 124, 9, 64, pal$wood_hi),
    rect(-m / 2, face - 62, m, 40, pal$wood_dark, 7),
    rect(-m / 2, face - 62, m, 12, pal$wood_top, 6),
    rect(-word_width / 2 - 4, face - 22, word_width + 8, 11, pal$pad),
    rect(seg_x + 1.5, face - 11, seg_width - 3, 11, inks, 2),
    # Motion marks either side
    line(c(-1, 1) * (m / 2 + 20), face - 40, face + 4, ".55"),
    line(c(-1, 1) * (m / 2 + 36), face - 30, face - 4, ".35")
  )
}

# ---- Composition -------------------------------------------------------------

# Local frame at the hex centre, turned so x runs along the lower-right edge
baseline <- 72
earlier <- data.frame(
  x = c(-250, 250, -125, 125, -280, 280, -185, 185),
  y = baseline + c(0, 0, 100, 100, -100, -100, -200, -200)
)
art <- c(
  mapply(print_word, earlier$x, earlier$y, MoreArgs = list(fresh = FALSE)),
  print_word(0, baseline, fresh = TRUE),
  stamp(baseline - 52)
)
body <- sprintf('<g transform="translate(%s %s) rotate(-30)">%s</g>', CX, CY, paste(art, collapse = ""))

# ---- Sticker -------------------------------------------------------------------

hx <- hexagon(); hx_in <- hexagon(R - band / cos(pi / 6))
defs <- c(
  sprintf('<clipPath id="hex"><polygon points="%s"/></clipPath>', pts(hx$x, hx$y)),
  sprintf('<path id="l%s" d="%s"/>', seq_along(letters), vapply(letters, `[[`, "", "d"))
)
svg <- paste0(
  sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %s %s" role="img" aria-label="vecrep hex sticker">', W, H),
  '<defs>', paste(defs, collapse = ""), '</defs>',
  sprintf('<polygon points="%s" fill="%s"/>', pts(hx$x, hx$y), pal$bg),
  sprintf('<g clip-path="url(#hex)">%s</g>', body),
  sprintf('<path d="M%s Z M%s Z" fill="%s" fill-rule="evenodd"/></svg>',
          pts(hx$x, hx$y), pts(rev(hx_in$x), rev(hx_in$y)), pal$border)
)
writeLines(svg, out_file)
