# Flow diagram of the study reports (STROBE style), drawn with ggplot2 only.
# The caller passes the text of the boxes; positions and arrows are computed here.
#
#   p <- flow_diagram(
#     nodes = c("All reports\nn = 100", "Eligible\nn = 40", "Analysed\nn = 38"),
#     exclusions = c("Not eligible\nn = 60", NA))   # length(nodes) - 1; NA draws no side box
#   # The last node can branch into several boxes:
#   #   flow_diagram(nodes, exclusions, split = c("Group A\nn = 20", "Group B\nn = 18"))
#   # Each branch can have an exclusion and a final box:
#   #   flow_diagram("All reports", split = c("Flagged", "Other"),
#   #     split_exclusions = c("Excluded on review", NA), split_final = c("Analysed", NA))
#
# The return value is a ggplot object. Box heights follow from the number of text lines.

suppressPackageStartupMessages(library(ggplot2))

# Labels with non-ASCII characters need a font that has them.
.has_nonascii <- function(x) any(grepl("[^\x01-\x7F]", x), na.rm = TRUE)

.pick_font <- function(font, labels) {
  if (!is.null(font)) return(font)
  if (!.has_nonascii(labels)) return("")            # ASCII only: default sans
  for (f in c("Yu Gothic", "Meiryo", "MS Gothic", "Noto Sans CJK JP")) {
    ok <- tryCatch({ grDevices::windowsFonts(jp = grDevices::windowsFont(f)); TRUE },
                   error = function(e) FALSE)
    if (ok) return(f)
  }
  ""
}

flow_diagram <- function(nodes,
                         exclusions = NULL,   # length(nodes) - 1; NA or "" draws no side box
                         split = NULL,        # boxes that branch from the last node
                         split_exclusions = NULL,
                         split_final = NULL,
                         font = NULL,
                         box_fill = "white", box_color = "black",
                         text_color = "black", text_size = 3.7,
                         main_w = 4.6, excl_w = 4.2, gap_x = 1.0,
                         line_h = 0.5, pad = 0.34, gap_v = 0.7) {
  stopifnot(length(nodes) >= 1)
  N <- length(nodes)
  if (is.null(split) && (!is.null(split_exclusions) || !is.null(split_final))) {
    stop("split_exclusions and split_final require split")
  }
  if (!is.null(split_exclusions) && length(split_exclusions) != length(split)) {
    stop("split_exclusions must have the same length as split")
  }
  if (!is.null(split_final) && length(split_final) != length(split)) {
    stop("split_final must have the same length as split")
  }
  has_final <- !is.na(split_final) & nzchar(split_final)
  has_excl <- !is.na(split_exclusions) & nzchar(split_exclusions)
  if (any(has_excl) && (is.null(split_final) || any(has_excl & !has_final))) {
    stop("Each split_exclusions label requires a split_final label on the same branch")
  }
  fam <- .pick_font(font, c(nodes, exclusions, split, split_exclusions, split_final))

  nlines <- function(s) vapply(strsplit(s, "\n", fixed = TRUE), length, 1L)

  # ---- Main boxes, top to bottom ----
  x_main <- 0
  hN <- nlines(nodes) * line_h + pad
  ytop <- 0; ymin <- numeric(N); ymax <- numeric(N)
  for (i in seq_len(N)) {
    ymax[i] <- ytop; ymin[i] <- ytop - hN[i]
    ytop <- ymin[i] - gap_v
  }
  yc <- (ymin + ymax) / 2
  boxes <- data.frame(x = x_main, y = yc, w = main_w, h = hN,
                      lab = nodes, kind = "main", stringsAsFactors = FALSE)

  segs <- data.frame()
  add_seg <- function(x, xend, y, yend, head) segs <<- rbind(segs,
    data.frame(x = x, xend = xend, y = y, yend = yend, head = head))

  # ---- Arrows between the main boxes, and exclusions to the right ----
  x_excl <- x_main + main_w/2 + gap_x + excl_w/2
  for (i in seq_len(N - 1)) {
    jy <- (ymin[i] + ymax[i + 1]) / 2     # middle of the gap
    ex <- if (!is.null(exclusions) && length(exclusions) >= i) exclusions[i] else NA
    if (!is.na(ex) && nzchar(ex)) {
      add_seg(x_main, x_main, ymin[i], jy, FALSE)         # box to branching point
      add_seg(x_main, x_main, jy, ymax[i + 1], TRUE)      # branching point to next box
      he <- nlines(ex) * line_h + pad
      boxes <- rbind(boxes, data.frame(x = x_excl, y = jy, w = excl_w, h = he,
                                       lab = ex, kind = "excl", stringsAsFactors = FALSE))
      add_seg(x_main, x_excl - excl_w/2, jy, jy, TRUE)    # to the exclusion box
    } else {
      add_seg(x_main, x_main, ymin[i], ymax[i + 1], TRUE) # straight down
    }
  }

  # ---- Branches from the last box ----
  if (!is.null(split) && length(split) > 0) {
    K <- length(split); hs <- nlines(split) * line_h + pad
    sw <- main_w * 0.92
    span <- (K - 1) * (sw + 0.5)
    sx <- seq(-span/2, span/2, length.out = K)
    bus_y <- ymin[N] - gap_v                       # height of the horizontal line
    sy_top <- bus_y - gap_v * 0.4
    add_seg(x_main, x_main, ymin[N], bus_y, FALSE) # last box to horizontal line
    if (K > 1) add_seg(min(sx), max(sx), bus_y, bus_y, FALSE)  # horizontal line
    for (k in seq_len(K)) {
      yc_k <- sy_top - hs[k]/2
      add_seg(sx[k], sx[k], bus_y, yc_k + hs[k]/2, TRUE)
      boxes <- rbind(boxes, data.frame(x = sx[k], y = yc_k, w = sw, h = hs[k],
                                       lab = split[k], kind = "split", stringsAsFactors = FALSE))
      if (!is.null(split_final) && has_final[k]) {
        split_bottom <- yc_k - hs[k]/2
        final_top <- split_bottom - gap_v
        hf <- nlines(split_final[k]) * line_h + pad
        boxes <- rbind(boxes, data.frame(x = sx[k], y = final_top - hf/2, w = sw, h = hf,
                                         lab = split_final[k], kind = "split_final",
                                         stringsAsFactors = FALSE))
        if (!is.null(split_exclusions) && has_excl[k]) {
          jy <- (split_bottom + final_top) / 2
          side <- if (sx[k] < 0) -1 else 1
          xe <- sx[k] + side * (sw/2 + gap_x + excl_w/2)
          he <- nlines(split_exclusions[k]) * line_h + pad
          add_seg(sx[k], sx[k], split_bottom, jy, FALSE)
          add_seg(sx[k], sx[k], jy, final_top, TRUE)
          boxes <- rbind(boxes, data.frame(x = xe, y = jy, w = excl_w, h = he,
                                           lab = split_exclusions[k], kind = "split_excl",
                                           stringsAsFactors = FALSE))
          add_seg(sx[k], xe - side * excl_w/2, jy, jy, TRUE)
        } else {
          add_seg(sx[k], sx[k], split_bottom, final_top, TRUE)
        }
      }
    }
  }

  boxes$xmin <- boxes$x - boxes$w/2; boxes$xmax <- boxes$x + boxes$w/2
  boxes$ymin <- boxes$y - boxes$h/2; boxes$ymax <- boxes$y + boxes$h/2

  arr <- arrow(length = unit(0.18, "cm"), type = "closed")
  p <- ggplot() +
    geom_rect(data = boxes, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
              fill = box_fill, color = box_color, linewidth = 0.4) +
    geom_text(data = boxes, aes(x = x, y = y, label = lab),
              size = text_size, lineheight = 0.95, color = text_color, family = fam)
  if (nrow(segs)) {
    sp <- segs[!segs$head, , drop = FALSE]; sa <- segs[segs$head, , drop = FALSE]
    if (nrow(sp)) p <- p + geom_segment(data = sp, aes(x = x, xend = xend, y = y, yend = yend),
                                        color = box_color, linewidth = 0.4)
    if (nrow(sa)) p <- p + geom_segment(data = sa, aes(x = x, xend = xend, y = y, yend = yend),
                                        arrow = arr, color = box_color, linewidth = 0.4)
  }
  # Fixed range and equal scales keep the boxes in shape and inside the panel.
  xr <- range(c(boxes$xmin, boxes$xmax)); yr <- range(c(boxes$ymin, boxes$ymax))
  mx <- diff(xr) * 0.04 + 0.25; my <- diff(yr) * 0.04 + 0.25
  p <- p + coord_fixed(ratio = 1, expand = FALSE,
                       xlim = c(xr[1]-mx, xr[2]+mx), ylim = c(yr[1]-my, yr[2]+my)) +
    theme_void()
  p
}
