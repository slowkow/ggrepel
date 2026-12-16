context("padding-displacement")

library(grid)

test_that("vertical repulsion keeps labels of different widths left aligned", {
  pdf(NULL, width = 6, height = 4)
  on.exit(dev.off())
  pushViewport(viewport())

  slopes <- 1 / 2^(0:5)
  p <- ggplot(data.frame(slope = slopes), aes(x = 0.5, y = slope, label = slope)) +
    geom_text_repel(hjust = 0, direction = "y", family = "mono", size = 5, seed = 42)

  children <- makeContent(layer_grob(p)[[1]])$children
  labels <- Filter(function(g) inherits(g, "text"), children)
  west <- vapply(labels, function(g) {
    convertX(grobX(g, "west"), "npc", TRUE)
  }, numeric(1), USE.NAMES = FALSE)
  expect_equal(west, rep(0.5, length(slopes)))
})

test_that("multiline text respects vertical justification and line spacing", {
  pdf(NULL, width = 6, height = 4)
  on.exit(dev.off())
  pushViewport(viewport())

  p <- ggplot(data.frame(x = 0.5, y = 0.5), aes(x, y, label = "one\ntwo")) +
    geom_text_repel(vjust = 0, size = 6, lineheight = 2, force = 0, max.iter = 0)

  text <- makeContent(layer_grob(p)[[1]])$children[["textrepelgrob1"]]
  expect_equal(convertY(grobY(text, "south"), "npc", TRUE), 0.5)
})

test_that("padding keeps the label anchored and its text centered", {
  pdf(NULL, width = 6, height = 4)
  on.exit(dev.off())
  pushViewport(viewport())

  p <- ggplot(data.frame(x = 0.2, y = 0.5), aes(x, y, label = "label")) +
    coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    geom_label_repel(
      hjust = 0, vjust = 0, nudge_x = 0.3, side = "left",
      box.padding = 1, label.padding = 0.25, force = 0, max.iter = 0
    )

  children <- makeContent(layer_grob(p)[[1]])$children
  rect <- children[["rectrepelgrob1"]]
  text <- children[["textrepelgrob1"]]
  segment <- children[["segmentrepelgrob1"]]

  expect_equal(convertX(rect$x, "npc", TRUE), 0.5)
  expect_equal(convertY(rect$y, "npc", TRUE), 0.5)
  expect_equal(convertX(segment$x1, "npc", TRUE), 0.5)
  expect_equal(
    convertX(text$x + grobWidth(text) / 2, "npc", TRUE),
    convertX(rect$x + rect$width / 2, "npc", TRUE)
  )
  expect_equal(
    convertY(text$y + grobHeight(text) / 2, "npc", TRUE),
    convertY(rect$y + rect$height / 2, "npc", TRUE)
  )
})
