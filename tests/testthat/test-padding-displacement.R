context("padding-displacement")

library(grid)

# Extract rendered text bounding boxes from a single-layer ggplot in panel native units.
rendered_text_boxes <- function(p) {
  pdf(NULL, width = 7, height = 5)
  on.exit(dev.off(), add = TRUE)
  gt <- ggplotGrob(p)
  panel <- gt$grobs[[which(gt$layout$name == "panel")]]
  pushViewport(viewport(width = unit(6, "inches"), height = unit(4, "inches")))
  on.exit(popViewport(), add = TRUE, after = FALSE)

  idx <- grep("repel|text", names(panel$children))
  g <- panel$children[[idx[1]]]
  out <- if (inherits(g, "textrepeltree")) {
    tr <- makeContent(g)
    tgs <- Filter(function(ch) inherits(ch, "text"), tr$children)
    do.call(
      rbind,
      lapply(tgs, function(tg) {
        data.frame(
          west = convertX(grobX(tg, "west"), "native", TRUE),
          east = convertX(grobX(tg, "east"), "native", TRUE),
          south = convertY(grobY(tg, "south"), "native", TRUE),
          north = convertY(grobY(tg, "north"), "native", TRUE)
        )
      })
    )
  } else {
    n <- length(g$label)
    do.call(
      rbind,
      lapply(seq_len(n), function(i) {
        gp_i <- do.call(
          gpar,
          lapply(g$gp, function(val) {
            if (length(val) >= i) val[i] else val[1]
          })
        )
        tg <- textGrob(
          label = g$label[i],
          x = g$x[i],
          y = g$y[i],
          rot = if (length(g$rot) >= i) g$rot[i] else g$rot[1],
          hjust = if (length(g$hjust) >= i) g$hjust[i] else g$hjust[1],
          vjust = if (length(g$vjust) >= i) g$vjust[i] else g$vjust[1],
          gp = gp_i
        )
        data.frame(
          west = convertX(grobX(tg, "west"), "native", TRUE),
          east = convertX(grobX(tg, "east"), "native", TRUE),
          south = convertY(grobY(tg, "south"), "native", TRUE),
          north = convertY(grobY(tg, "north"), "native", TRUE)
        )
      })
    )
  }
  rownames(out) <- NULL
  out
}

# Extract rendered label rectangle and text edges from geom_label_repel().
rendered_label_repel_boxes <- function(p) {
  pdf(NULL, width = 7, height = 5)
  on.exit(dev.off(), add = TRUE)
  gt <- ggplotGrob(p)
  panel <- gt$grobs[[which(gt$layout$name == "panel")]]
  pushViewport(viewport(width = unit(6, "inches"), height = unit(4, "inches")))
  on.exit(popViewport(), add = TRUE, after = FALSE)

  idx <- grep("labelrepeltree", names(panel$children))
  tr <- makeContent(panel$children[[idx[1]]])
  tgs <- Filter(function(ch) inherits(ch, "text"), tr$children)
  rgs <- Filter(function(ch) inherits(ch, "roundrect"), tr$children)

  do.call(
    rbind,
    lapply(seq_along(tgs), function(i) {
      tg <- tgs[[i]]
      rg <- rgs[[i]]
      rx <- convertX(rg$x, "native", TRUE)
      ry <- convertY(rg$y, "native", TRUE)
      rw <- convertWidth(rg$width, "native", TRUE)
      rh <- convertHeight(rg$height, "native", TRUE)
      hj <- rg$just[1]
      vj <- rg$just[2]
      data.frame(
        rwest = rx - hj * rw,
        reast = rx + (1 - hj) * rw,
        rsouth = ry - vj * rh,
        rnorth = ry + (1 - vj) * rh,
        twest = convertX(grobX(tg, "west"), "native", TRUE),
        teast = convertX(grobX(tg, "east"), "native", TRUE),
        tsouth = convertY(grobY(tg, "south"), "native", TRUE),
        tnorth = convertY(grobY(tg, "north"), "native", TRUE)
      )
    })
  )
}

test_that("geom_text_repel matches geom_text across padding, justification, font styles, and lineheight", {
  df <- data.frame(
    x = c(0.5, 0.5, 0.5),
    y = c(0.2, 0.5, 0.8),
    label = c("1", "0.5", "0.03125")
  )
  base <- ggplot(df, aes(x, y, label = label)) +
    coord_cartesian(xlim = c(0, 1.5), ylim = c(0, 1))

  cases <- list(
    list(
      hjust = 0,
      vjust = 0.5,
      box.padding = 0,
      point.padding = 0,
      fontface = "plain",
      family = "",
      size = 3.88,
      angle = 0
    ),
    list(
      hjust = 0,
      vjust = 0.5,
      box.padding = 0.25,
      point.padding = 0.5,
      fontface = "plain",
      family = "",
      size = 3.88,
      angle = 0
    ),
    list(
      hjust = 0,
      vjust = 0.5,
      box.padding = 1,
      point.padding = 1,
      fontface = "bold",
      family = "",
      size = 6,
      angle = 0
    ),
    list(
      hjust = 1,
      vjust = 0,
      box.padding = 0.5,
      point.padding = 0,
      fontface = "plain",
      family = "mono",
      size = 6,
      angle = 0
    ),
    list(
      hjust = -0.5,
      vjust = 1,
      box.padding = 1,
      point.padding = 0,
      fontface = "plain",
      family = "serif",
      size = 5,
      angle = 0
    ),
    list(
      hjust = 0,
      vjust = 0,
      box.padding = 0.5,
      point.padding = 0,
      fontface = "bold",
      family = "mono",
      size = 6,
      angle = 90
    )
  )

  for (cfg in cases) {
    ref <- rendered_text_boxes(
      base +
        geom_text(
          hjust = cfg$hjust,
          vjust = cfg$vjust,
          fontface = cfg$fontface,
          family = cfg$family,
          size = cfg$size,
          angle = cfg$angle
        )
    )
    rep <- rendered_text_boxes(
      base +
        geom_text_repel(
          hjust = cfg$hjust,
          vjust = cfg$vjust,
          box.padding = cfg$box.padding,
          point.padding = cfg$point.padding,
          fontface = cfg$fontface,
          family = cfg$family,
          size = cfg$size,
          angle = cfg$angle,
          direction = "y",
          force = 0,
          max.iter = 0,
          xlim = c(-Inf, Inf),
          ylim = c(-Inf, Inf)
        )
    )
    expect_equal(rep, ref, tolerance = 1e-6)
  }

  # Multiline text with custom lineheight should also match geom_text()
  df_ml <- data.frame(x = 0.5, y = 0.5, label = "line1\nline2\nline3")
  base_ml <- ggplot(df_ml, aes(x, y, label = label)) +
    coord_cartesian(xlim = c(0, 1), ylim = c(0, 1))
  ref_ml <- rendered_text_boxes(
    base_ml + geom_text(hjust = 0, vjust = 0, size = 6, lineheight = 2)
  )
  rep_ml <- rendered_text_boxes(
    base_ml +
      geom_text_repel(
        hjust = 0,
        vjust = 0,
        size = 6,
        lineheight = 2,
        box.padding = 0.5,
        force = 0,
        max.iter = 0,
        xlim = c(-Inf, Inf),
        ylim = c(-Inf, Inf)
      )
  )
  expect_equal(rep_ml, ref_ml, tolerance = 1e-6)
})

test_that("geom_text_repel preserves hjust alignment under vertical-only repulsion", {
  df <- data.frame(
    x = rep(1, 6),
    y = 1 / 2^(0:5),
    label = as.character(1 / 2^(0:5))
  )
  base <- ggplot(df, aes(x, y, label = label)) +
    coord_cartesian(xlim = c(0, 1.5), ylim = c(0, 1))

  ref_left <- rendered_text_boxes(
    base + geom_text(hjust = 0, family = "mono", size = 5)
  )
  for (bp in c(0, 0.25, 1)) {
    rep_left <- rendered_text_boxes(
      base +
        geom_text_repel(
          hjust = 0,
          family = "mono",
          size = 5,
          direction = "y",
          box.padding = bp,
          point.padding = 0.25,
          xlim = c(NA, Inf),
          seed = 42
        )
    )
    expect_equal(rep_left$west, ref_left$west, tolerance = 1e-6)
  }

  ref_right <- rendered_text_boxes(
    base + geom_text(hjust = 1, fontface = "bold", size = 5)
  )
  rep_right <- rendered_text_boxes(
    base +
      geom_text_repel(
        hjust = 1,
        fontface = "bold",
        size = 5,
        direction = "y",
        box.padding = 0.5,
        point.padding = 0.25,
        xlim = c(-Inf, NA),
        seed = 42
      )
  )
  expect_equal(rep_right$east, ref_right$east, tolerance = 1e-6)
})

test_that("geom_label_repel does not displace justified labels with box.padding or label.padding", {
  df <- data.frame(
    x = c(0.5, 0.5, 0.5),
    y = c(0.2, 0.5, 0.8),
    label = c("1", "0.5", "0.03125")
  )
  base <- ggplot(df, aes(x, y, label = label)) +
    coord_cartesian(xlim = c(0, 1.5), ylim = c(0, 1))
  ref_text <- rendered_text_boxes(base + geom_text(hjust = 0, vjust = 0))
  data_x <- ref_text$west
  data_y <- ref_text$south

  for (hj in c(0, 0.5, 1, -0.5)) {
    for (vj in c(0, 0.5, 1)) {
      b0 <- rendered_label_repel_boxes(
        base +
          geom_label_repel(
            hjust = hj,
            vjust = vj,
            box.padding = 0,
            label.padding = 0.25,
            direction = "y",
            force = 0,
            max.iter = 0,
            xlim = c(-Inf, Inf),
            ylim = c(-Inf, Inf)
          )
      )
      b25 <- rendered_label_repel_boxes(
        base +
          geom_label_repel(
            hjust = hj,
            vjust = vj,
            box.padding = 0.25,
            label.padding = 0.25,
            direction = "y",
            force = 0,
            max.iter = 0,
            xlim = c(-Inf, Inf),
            ylim = c(-Inf, Inf)
          )
      )
      b1 <- rendered_label_repel_boxes(
        base +
          geom_label_repel(
            hjust = hj,
            vjust = vj,
            box.padding = 1,
            label.padding = 0.25,
            direction = "y",
            force = 0,
            max.iter = 0,
            xlim = c(-Inf, Inf),
            ylim = c(-Inf, Inf)
          )
      )

      # box.padding must not displace label rectangles or text
      expect_equal(b25, b0, tolerance = 1e-6)
      expect_equal(b1, b0, tolerance = 1e-6)

      # Text must remain centered inside its rounded rectangle
      expect_equal(
        b25$twest - b25$rwest,
        b25$reast - b25$teast,
        tolerance = 1e-6
      )
      expect_equal(
        b25$tsouth - b25$rsouth,
        b25$rnorth - b25$tnorth,
        tolerance = 1e-6
      )

      # Anchor edge must match the data point for standard justifications
      if (hj == 0) {
        expect_equal(b25$rwest, data_x, tolerance = 1e-6)
      }
      if (hj == 0.5) {
        expect_equal((b25$rwest + b25$reast) / 2, data_x, tolerance = 1e-6)
      }
      if (hj == 1) {
        expect_equal(b25$reast, data_x, tolerance = 1e-6)
      }
      if (vj == 0) {
        expect_equal(b25$rsouth, data_y, tolerance = 1e-6)
      }
      if (vj == 0.5) {
        expect_equal((b25$rsouth + b25$rnorth) / 2, data_y, tolerance = 1e-6)
      }
      if (vj == 1) expect_equal(b25$rnorth, data_y, tolerance = 1e-6)
    }
  }

  # Vertical-only repulsion preserves left edge alignment regardless of box.padding
  rep_y <- rendered_label_repel_boxes(
    base +
      geom_label_repel(
        hjust = 0,
        vjust = 0.5,
        box.padding = 0.5,
        point.padding = 0.25,
        direction = "y",
        xlim = c(NA, Inf),
        seed = 42
      )
  )
  expect_equal(rep_y$rwest, data_x, tolerance = 1e-6)

  # Segment endpoints stay on the rendered rounded rectangle boundary for hjust = 0 and 1
  for (hj in c(0, 1)) {
    p_seg <- ggplot(
      data.frame(x = 0.5, y = 0.5, label = "label"),
      aes(x, y, label = label)
    ) +
      geom_label_repel(
        hjust = hj,
        vjust = 0.5,
        box.padding = 1,
        label.padding = 0.25,
        nudge_x = 0.2,
        min.segment.length = 0,
        force = 0,
        max.iter = 0,
        xlim = c(-Inf, Inf),
        ylim = c(-Inf, Inf)
      ) +
      coord_cartesian(xlim = c(0, 1), ylim = c(0, 1))
    pdf(NULL, width = 7, height = 5)
    gt <- ggplotGrob(p_seg)
    panel <- gt$grobs[[which(gt$layout$name == "panel")]]
    pushViewport(viewport(
      width = unit(6, "inches"),
      height = unit(4, "inches")
    ))
    tr <- makeContent(panel$children[[grep(
      "labelrepeltree",
      names(panel$children)
    )[1]]])
    seg <- Filter(function(ch) inherits(ch, "curve"), tr$children)[[1]]
    rg <- Filter(function(ch) inherits(ch, "roundrect"), tr$children)[[1]]
    rx <- convertX(rg$x, "native", TRUE)
    rw <- convertWidth(rg$width, "native", TRUE)
    rwest <- rx - rg$just[1] * rw
    sx1 <- convertX(seg$x1, "native", TRUE)
    popViewport()
    dev.off()
    expect_equal(sx1, rwest, tolerance = 1e-6)
  }
})
