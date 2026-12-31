# The drawing of a forest plot, for a landscape page.
#
# Each column is one panel. All panels share a vertical axis in inches from the
# top, so a row that takes several lines moves the rows below it. The figure is
# 10 inches wide, and its height follows from the rows.

.FOREST_WIDTH <- 10
# With the risk of each arm, the figure is narrower. Its text then has 7 points
# or more when a portrait page makes the figure 7 inches wide.
.FOREST_WIDTH_RISK <- 8.4
.FOREST_MARGIN <- 0.1
# Points at the size of the figure. No text of the figure is smaller than 8.
.FOREST_PT <- 8.5
.FOREST_LINE <- 0.142
.FOREST_GAP <- 0.14
# A cell with a sentence, such as that of a withheld estimate. It can wrap.
.FOREST_WORDS <- "[a-z]{4}"


#' Add the cells that the figure shows and the table does not
#'
#' The figure shows the observed events of each arm. It rounds every risk
#' difference by one rule: one decimal when the largest absolute value in the
#' figure is under 10 per 10,000, and none otherwise.
#'
#' @param df The rows of `.forest_text_cells()`. The function adds
#'   `shown_int`, `shown_cmp` and `shown_rd` by reference.
#' @noRd
.forest_add_shown <- function(df) {
  events <- function(x) {
    text <- vapply(x, .ff_num, "")
    return(ifelse(is.na(text), "-", text))
  }
  data.table::set(df, j = "shown_int", value = events(df$events_unweighted_int))
  data.table::set(df, j = "shown_cmp", value = events(df$events_unweighted_cmp))
  if (.exhibit_all_ccw(df)) {
    for (side in c("int", "cmp")) {
      risk <- .exhibit_risk_cells(df, side)
      data.table::set(df, j = paste0("shown_", side), value = risk)
    }
  }
  at <- which(df$plottable)
  values <- 10000 * c(df$rd[at], df$rd_lo[at], df$rd_hi[at])
  digits <- if (length(values) && max(abs(values)) < 10) 1L else 0L
  number <- function(x) return(.forest_signed(10000 * x[at], digits))
  shown <- df$txt_rd
  shown[at] <- paste0(
    number(df$rd),
    " (",
    number(df$rd_lo),
    " to ",
    number(df$rd_hi),
    ")"
  )
  data.table::set(df, j = "shown_rd", value = shown)
  return(invisible(df))
}

# A signed number. A value that rounds to zero has no sign.
.forest_signed <- function(x, digits) {
  x <- round(x, digits)
  text <- formatC(abs(x), format = "f", digits = digits, big.mark = ",")
  return(paste0(ifelse(x > 0, "+", ifelse(x < 0, "-", "")), text))
}


#' The width of text in inches
#'
#' The font of the final device is not known here, and some are wider than
#' Helvetica. The factor leaves room for them.
#' @noRd
.forest_text_width <- function(x, bold = FALSE) {
  before <- grDevices::dev.cur()
  grDevices::pdf(NULL)
  own <- grDevices::dev.cur()
  on.exit({
    grDevices::dev.off(own)
    if (before > 1L) grDevices::dev.set(before)
  })
  gp <- grid::gpar(fontsize = .FOREST_PT, fontface = if (bold) 2L else 1L)
  width <- vapply(
    x,
    function(text) {
      box <- grid::grobWidth(grid::textGrob(text, gp = gp))
      return(grid::convertWidth(box, "in", valueOnly = TRUE))
    },
    1,
    USE.NAMES = FALSE
  )
  return(1.15 * width)
}

#' Break text into lines of at most `width` inches, between words
#'
#' A line break of the text stays.
#' @noRd
.forest_wrap <- function(x, width, bold = FALSE) {
  width <- rep_len(width, length(x))
  return(vapply(
    seq_along(x),
    function(i) {
      lines <- strsplit(x[i], "\n", fixed = TRUE)[[1L]]
      if (!length(lines)) {
        return("")
      }
      lines <- lapply(lines, .forest_wrap_line, width = width[i], bold = bold)
      return(paste(unlist(lines), collapse = "\n"))
    },
    ""
  ))
}

.forest_wrap_line <- function(line, width, bold) {
  words <- strsplit(line, " ", fixed = TRUE)[[1L]]
  out <- character(0)
  while (length(words)) {
    # The width of the line up to each word.
    upto <- vapply(
      seq_along(words),
      function(k) return(paste(words[seq_len(k)], collapse = " ")),
      ""
    )
    fits <- which(.forest_text_width(upto, bold) <= width + 1e-6)
    k <- max(1L, fits)
    out <- c(out, upto[k])
    words <- words[-seq_len(k)]
  }
  return(out)
}

.forest_lines <- function(x) {
  return(lengths(strsplit(paste0(x, " "), "\n", fixed = TRUE)))
}

.forest_longest_word <- function(x, bold = FALSE) {
  words <- unlist(strsplit(x, "[ \n]"))
  return(if (length(words)) max(.forest_text_width(words, bold)) else 0)
}


#' Draw the rows of a forest plot
#'
#' @param lines The rows of `.forest_layout_rows()`.
#' @param arms The headings of the two columns with events.
#' @param header The heading above the labels.
#' @param horizon The follow-up that all rows share, in weeks, or `NULL`.
#' @param level The confidence level.
#' @param title The title, or `NULL`.
#' @param counts What the two columns beside the labels hold.
#' @param note A sentence below the figure, or `NULL`.
#' @return A list with `plot`, `width` and `height`, in inches.
#' @noRd
.forest_draw <- function(
  lines,
  arms,
  header,
  horizon,
  level,
  title,
  counts = "events",
  note = NULL
) {
  has_rd <- any(nzchar(lines$shown_rd))
  at <- if (!is.null(horizon)) paste("at", .ff_horizon(horizon), "weeks")
  ci <- paste0("(", .ff_conf_pct(level), "% CI)")
  heads <- c(
    label = header,
    int = paste0(arms[["intervention"]], "\n", counts),
    cmp = paste0(arms[["comparator"]], "\n", counts),
    rd = paste(c("Risk difference", "per 10,000", at, ci), collapse = "\n"),
    rr = paste(c("Risk ratio", at, ci), collapse = "\n")
  )
  body <- list(
    label = lines$txt_desc,
    int = lines$shown_int,
    cmp = lines$shown_cmp,
    rd = lines$shown_rd,
    rr = lines$txt_rr
  )
  full <- if (counts == "events") .FOREST_WIDTH else .FOREST_WIDTH_RISK
  widths <- .forest_widths(lines, heads, body, has_rd, full)
  heads <- vapply(
    names(heads),
    function(k) {
      return(.forest_wrap(heads[[k]], widths[[k]] - .FOREST_GAP, bold = TRUE))
    },
    ""
  )
  data <- lines$row_type == "data"
  # A heading can run over the columns with events, which are empty beside it.
  room <- widths[["label"]] - .FOREST_GAP - lines$indent
  room[!data] <- room[!data] + widths[["int"]] + widths[["cmp"]]
  body$label <- ifelse(
    data,
    .forest_wrap(body$label, room),
    .forest_wrap(body$label, room, bold = TRUE)
  )
  words <- grepl(.FOREST_WORDS, body$rd)
  body$rd[words] <- .forest_wrap(
    body$rd[words],
    widths[["rd"]] - .FOREST_GAP
  )

  top <- max(.forest_lines(heads)) * .FOREST_LINE + 0.08
  rows <- do.call(pmax, lapply(body, .forest_lines))
  height <- rows * .FOREST_LINE + 0.06
  before <- ifelse(lines$row_type == "header" & seq_along(rows) > 1L, 0.08, 0)
  end <- top + cumsum(before + height)
  y <- end - height / 2
  axis <- .forest_axis(lines, arms, widths[["plot"]])
  bottom <- max(end) + 0.05
  total <- bottom + if (has_rd) axis$height else 0.05

  column <- function(k) {
    indent <- if (k == "label") lines$indent else 0
    return(.forest_column(
      body[[k]],
      heads[[k]],
      indent,
      y,
      top,
      lines$row_type,
      widths[[k]]
    ))
  }
  panels <- list(column("label"), column("int"), column("cmp"))
  columns <- c("label", "int", "cmp")
  if (has_rd) {
    panels <- c(panels, list(.forest_marks(lines, y, top, bottom, axis)))
    panels <- c(panels, list(column("rd")))
    columns <- c(columns, "plot", "rd")
  }
  panels <- c(panels, list(column("rr")))
  columns <- c(columns, "rr")
  panels <- lapply(panels, function(p) {
    return(
      p +
        ggplot2::scale_y_reverse(
          limits = c(total, 0),
          breaks = NULL,
          expand = ggplot2::expansion(0)
        ) +
        ggplot2::theme_void() +
        ggplot2::theme(plot.margin = ggplot2::margin())
    )
  })
  plot <- patchwork::wrap_plots(panels, widths = widths[columns], nrow = 1L)
  if (!is.null(note)) {
    note <- .forest_wrap(note, full - 2 * .FOREST_MARGIN)
  }
  edge <- ggplot2::margin(
    .FOREST_MARGIN,
    .FOREST_MARGIN,
    .FOREST_MARGIN,
    .FOREST_MARGIN,
    unit = "in"
  )
  plot <- plot +
    patchwork::plot_annotation(
      title = title,
      caption = note,
      theme = ggplot2::theme(
        plot.margin = edge,
        plot.caption = ggplot2::element_text(hjust = 0, size = .FOREST_PT),
        plot.title = ggplot2::element_text(face = "bold", size = 11)
      )
    )
  height <- total + 2 * .FOREST_MARGIN + if (is.null(title)) 0 else 0.3
  if (!is.null(note)) {
    height <- height + .forest_lines(note) * .FOREST_LINE + 0.1
  }
  return(list(plot = plot, width = full, height = height))
}


#' The width of each column, which add up to the figure
#'
#' The columns with numbers take what their text needs. The labels take what
#' they need while the drawn intervals keep 2.4 inches, or 1.5 inches in a
#' figure narrower than `.FOREST_WIDTH`.
#' @noRd
.forest_widths <- function(
  lines,
  heads,
  body,
  has_rd,
  full = .FOREST_WIDTH
) {
  narrow <- full < .FOREST_WIDTH
  need <- function(k, low, high) {
    x <- body[[k]][!grepl(.FOREST_WORDS, body[[k]])]
    head <- strsplit(heads[[k]], "\n", fixed = TRUE)[[1L]]
    own <- max(
      0,
      .forest_text_width(x),
      # A long name of an arm wraps from this width on.
      min(1, max(.forest_text_width(head, bold = TRUE))),
      .forest_longest_word(head, bold = TRUE)
    )
    return(min(high, max(low, own + .FOREST_GAP)))
  }
  out <- c(
    label = 0,
    int = need("int", 0.75, if (narrow) 0.8 else 1.4),
    cmp = need("cmp", 0.75, if (narrow) 0.8 else 1.4),
    plot = 0,
    rd = if (has_rd) need("rd", 1.15, 2.1) else 0,
    rr = need("rr", 1, 1.6)
  )
  rest <- full - 2 * .FOREST_MARGIN - sum(out)
  if (!has_rd) {
    out[["label"]] <- rest
    return(out)
  }
  data <- lines$row_type == "data"
  labels <- .forest_text_width(body$label[data]) + lines$indent[data]
  wanted <- max(1.5, labels + .FOREST_GAP)
  out[["label"]] <- min(wanted, rest - if (narrow) 1.5 else 2.4)
  out[["plot"]] <- rest - out[["label"]]
  return(out)
}


#' One column of text
#'
#' The first layer is the heading and the second the rows. The labels have a
#' third layer with the headings of the groups.
#'
#' @param text The text of each line of the figure.
#' @param head The heading of the column.
#' @param indent The indent of each line, in inches.
#' @param y The middle of each line, in inches from the top.
#' @param top The bottom of the headings.
#' @param type The type of each line.
#' @param width The width of the column, in inches.
#' @return A ggplot.
#' @noRd
.forest_column <- function(text, head, indent, y, top, type, width) {
  x <- label <- face <- NULL # nolint
  size <- .FOREST_PT / ggplot2::.pt
  d <- data.table::data.table(x = indent, y = y, label = text, type = type)
  heading <- data.table::data.table(x = 0, y = top - 0.06, label = head)
  is_data <- d$type == "data"
  add <- function(p, d, ...) {
    return(
      p +
        ggplot2::geom_text(
          data = d,
          ggplot2::aes(x = x, y = y, label = label),
          hjust = 0,
          size = size,
          lineheight = 0.95,
          ...
        )
    )
  }
  p <- ggplot2::ggplot()
  p <- add(p, heading, vjust = 0, fontface = "bold")
  p <- add(p, d[is_data])
  groups <- d[!is_data & nzchar(d$label)]
  if (nrow(groups)) {
    face <- ifelse(groups$type == "header", "bold", "bold.italic")
    p <- add(p, groups, fontface = face)
  }
  return(
    p +
      ggplot2::scale_x_continuous(
        limits = c(0, width),
        expand = ggplot2::expansion(0)
      ) +
      ggplot2::coord_cartesian(clip = "off")
  )
}


#' The axis of the drawn risk differences
#'
#' Zero has room on both sides, so that the text below the axis can say which
#' arm each side favours.
#'
#' @param lines The rows of the figure.
#' @param arms The names of the arms.
#' @param width The width of the panel, in inches.
#' @return A list with the limits, the breaks, the texts and the height.
#' @noRd
.forest_axis <- function(lines, arms, width) {
  if (width <= 0) {
    return(list(height = 0))
  }
  drawn <- which(lines$plottable)
  values <- 10000 *
    c(0, lines$rd[drawn], lines$rd_lo[drawn], lines$rd_hi[drawn])
  low <- min(values)
  high <- max(values)
  if (low == high) {
    low <- -1
    high <- 1
  }
  favours <- paste("Favours", arms[c("intervention", "comparator")])
  # A long name wraps, so that the intervals keep most of the panel.
  whole <- min(0.36, (max(.forest_text_width(favours)) + 0.1) / width)
  word <- min(0.45, (.forest_longest_word(favours) + 0.1) / width)
  share <- max(0.2, whole, word)
  low <- min(low, -high * share / (1 - share))
  high <- max(high, -low * share / (1 - share))
  # An interval MUST NOT end at the edge of the panel.
  edge <- 0.05 * (high - low)
  limits <- c(low - edge, high + edge)
  breaks <- pretty(limits, n = 5)
  breaks <- breaks[breaks >= limits[1L] & breaks <= limits[2L]]
  inch <- diff(limits) / width
  side <- abs(limits) / inch - 0.08
  text <- c(
    .forest_wrap(favours[1L], side[1L]),
    .forest_wrap(favours[2L], side[2L])
  )
  below <- 0.36 + max(.forest_lines(text)) * .FOREST_LINE + 0.08
  return(list(
    limits = limits,
    breaks = breaks,
    favours = text,
    inch = inch,
    title_y = below,
    height = below + .FOREST_LINE + 0.05
  ))
}


#' The drawn risk differences with their axis
#'
#' The first three layers are the line at zero, the intervals and the points. A
#' row without an interval has no mark.
#'
#' @param lines The rows of the figure.
#' @param y,top,bottom Positions in inches from the top.
#' @param axis The list of `.forest_axis()`.
#' @return A ggplot. Its horizontal axis is the risk difference per 10,000.
#' @noRd
.forest_marks <- function(lines, y, top, bottom, axis) {
  x <- xend <- label <- NULL # nolint
  size <- .FOREST_PT / ggplot2::.pt
  drawn <- which(lines$plottable)
  marks <- data.table::data.table(
    y = y[drawn],
    x = 10000 * lines$rd[drawn],
    low = 10000 * lines$rd_lo[drawn],
    high = 10000 * lines$rd_hi[drawn]
  )
  low <- high <- NULL # nolint
  ticks <- data.table::data.table(
    x = axis$breaks,
    label = trimws(.doc_count(axis$breaks))
  )
  sides <- data.table::data.table(
    x = c(-1, 1) * 0.06 * axis$inch,
    xend = c(-1, 1) * 0.36 * axis$inch,
    label = axis$favours,
    hjust = c(1, 0)
  )
  text <- function(d, y, ...) {
    return(ggplot2::geom_text(
      data = d,
      ggplot2::aes(x = x, label = label),
      y = -y,
      size = size,
      lineheight = 0.95,
      vjust = 1,
      ...
    ))
  }
  arrow <- grid::arrow(length = grid::unit(0.05, "in"), type = "closed")
  return(
    ggplot2::ggplot() +
      ggplot2::annotate(
        "segment",
        x = 0,
        xend = 0,
        y = top,
        yend = bottom,
        colour = "grey55",
        linetype = 2
      ) +
      ggplot2::geom_linerange(
        data = marks,
        ggplot2::aes(y = y, xmin = low, xmax = high),
        linewidth = 0.5
      ) +
      ggplot2::geom_point(
        data = marks,
        ggplot2::aes(x = x, y = y),
        shape = 15,
        size = 1.8
      ) +
      ggplot2::annotate(
        "segment",
        x = axis$limits[1L],
        xend = axis$limits[2L],
        y = bottom,
        yend = bottom
      ) +
      ggplot2::geom_segment(
        data = ticks,
        ggplot2::aes(x = x, xend = x),
        y = -bottom,
        yend = -(bottom + 0.05)
      ) +
      text(ticks, bottom + 0.08) +
      ggplot2::geom_segment(
        data = sides,
        ggplot2::aes(x = x, xend = xend),
        y = -(bottom + 0.29),
        yend = -(bottom + 0.29),
        arrow = arrow
      ) +
      text(sides, bottom + 0.36, hjust = sides$hjust) +
      text(
        data.table::data.table(
          x = mean(axis$limits),
          label = "Risk difference per 10,000"
        ),
        bottom + axis$title_y
      ) +
      ggplot2::scale_x_continuous(
        limits = axis$limits,
        breaks = axis$breaks,
        expand = ggplot2::expansion(0)
      ) +
      ggplot2::coord_cartesian(clip = "off")
  )
}
