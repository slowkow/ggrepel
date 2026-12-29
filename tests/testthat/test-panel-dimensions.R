draw_repel_in_viewport <- function(geom, width, height) {
  grDevices::pdf(file = NULL)
  device <- grDevices::dev.cur()
  on.exit(suppressWarnings(grDevices::dev.off(device)))

  data <- data.frame(x = 1, y = 1, label = "A")
  plot <- ggplot(data, aes(x, y, label = label)) + geom(seed = 1)
  grob <- ggplot2::layer_grob(plot)[[1L]]
  grid::pushViewport(grid::viewport(
    width = grid::unit(width, "inch"),
    height = grid::unit(height, "inch")
  ))
  grid::grid.draw(grob)
}

test_that("text and label layers explain zero panel dimensions", {
  for (geom in list(geom_text_repel, geom_label_repel)) {
    expect_error(
      draw_repel_in_viewport(geom, 0, 2),
      "The plot panel has zero width or height\\."
    )
    expect_error(
      draw_repel_in_viewport(geom, 2, 0),
      "The plot panel has zero width or height\\."
    )
    expect_error(draw_repel_in_viewport(geom, 0.01, 2), NA)
  }
})

test_that("marquee layers explain zero panel dimensions", {
  skip_if_not_installed("marquee")

  expect_error(
    draw_repel_in_viewport(geom_marquee_repel, 0, 2),
    "The plot panel has zero width or height\\."
  )
  expect_error(
    draw_repel_in_viewport(geom_marquee_repel, 2, 0),
    "The plot panel has zero width or height\\."
  )
  expect_error(draw_repel_in_viewport(geom_marquee_repel, 0.01, 2), NA)
})
