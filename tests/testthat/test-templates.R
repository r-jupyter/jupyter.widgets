# Layout templates are GridBox widgets for the frontend: the protocol sends
# their children and their layout's CSS grid, never their local traits.

grid_of <- function(kernel, widget) {
  layout <- widget$layout
  state <- list()
  for (message in kernel$sent(layout$comm)) {
    state[names(message$data$state)] <- message$data$state
  }
  state[c("grid_template_areas", "grid_template_columns", "grid_template_rows")]
}

children_of <- function(kernel, widget) {
  for (message in rev(kernel$sent(widget$comm))) {
    if ("children" %in% names(message$data$state)) {
      return(sub("^IPY_MODEL_", "", unlist(message$data$state$children)))
    }
  }
}

test_that("an AppLayout is a GridBox with its CSS grid", {
  kernel <- hera::local_mock_kernel()
  header <- Button("Header")
  center <- Textarea()
  footer <- Label("Footer")
  app <- AppLayout(
    header = header,
    center = center,
    footer = footer,
    pane_heights = c("40px", 1, "40px")
  )
  open <- kernel$sent(app$comm)[[1]]
  expect_identical(open$data$state$`_model_name`, "GridBoxModel")
  expect_false(any(
    c("header", "merge", "pane_widths", "grid_gap") %in% names(open$data$state)
  ))
  # The comm opens with the children
  expect_setequal(
    sub("^IPY_MODEL_", "", unlist(open$data$state$children)),
    c(header$model_id, center$model_id, footer$model_id)
  )
  expect_identical(
    grid_of(kernel, app),
    list(
      grid_template_areas = '"header header header"\n"center center center"\n"footer footer footer"',
      grid_template_columns = "1fr 2fr 1fr",
      grid_template_rows = "40px 1fr 40px"
    )
  )
  expect_identical(
    last_sent(kernel, header$layout)$data$state,
    list(grid_area = "header")
  )
})

test_that("an AppLayout merges empty areas as ipywidgets does", {
  kernel <- hera::local_mock_kernel()
  areas <- function(...) {
    app <- AppLayout(...)
    grid_of(kernel, app)$grid_template_areas
  }
  expect_identical(
    areas(center = Button()),
    '"center center center"\n"center center center"\n"center center center"'
  )
  expect_identical(
    areas(left_sidebar = Button(), center = Button()),
    '"left-sidebar center center"'
  )
  expect_identical(
    areas(header = Button(), footer = Button()),
    '"header"\n"footer"'
  )
  expect_identical(
    areas(left_sidebar = Button(), right_sidebar = Button()),
    '"left-sidebar right-sidebar"'
  )
  expect_identical(
    areas(left_sidebar = Button(), right_sidebar = Button(), merge = FALSE),
    '"header header header"\n"left-sidebar center right-sidebar"\n"footer footer footer"'
  )
})

test_that("an AppLayout follows its areas and sizes", {
  kernel <- hera::local_mock_kernel()
  center <- Textarea()
  app <- AppLayout(center = center)
  left <- Button("Left")
  app$left_sidebar <- left
  expect_setequal(children_of(kernel, app), c(left$model_id, center$model_id))
  expect_identical(
    grid_of(kernel, app)$grid_template_areas,
    '"left-sidebar center center"'
  )
  app$pane_widths <- c("200px", 1, "20%")
  expect_identical(grid_of(kernel, app)$grid_template_columns, "200px 1fr 20%")
  app$left_sidebar <- NULL
  expect_identical(children_of(kernel, app), center$model_id)
  expect_snapshot(error = TRUE, {
    AppLayout(pane_widths = c(1, 2))
    AppLayout(header = 1)
  })
})

test_that("templates give their CSS properties to their layout", {
  kernel <- hera::local_mock_kernel()
  app <- AppLayout(
    center = Button(),
    grid_gap = "5px",
    align_items = "top",
    height = "300px"
  )
  sent <- kernel$sent(app$layout$comm)
  state <- list()
  for (message in sent) {
    state[names(message$data$state)] <- message$data$state
  }
  expect_identical(state$grid_gap, "5px")
  expect_identical(state$align_items, "flex-start")
  expect_identical(state$height, "300px")
  app$align_items <- "bottom"
  app$width <- "50%"
  expect_identical(app$layout$align_items, "flex-end")
  expect_identical(
    last_sent(kernel, app$layout)$data$state,
    list(width = "50%")
  )
})

test_that("a TwoByTwoLayout merges empty areas as ipywidgets does", {
  kernel <- hera::local_mock_kernel()
  areas <- function(...) {
    grid_of(kernel, TwoByTwoLayout(...))$grid_template_areas
  }
  expect_identical(
    areas(top_left = Button(), bottom_right = Button()),
    '"top-left bottom-right"\n"top-left bottom-right"'
  )
  expect_identical(
    areas(top_left = Button(), top_right = Button(), bottom_left = Button()),
    '"top-left top-right"\n"bottom-left top-right"'
  )
  expect_identical(
    areas(top_left = Button(), top_right = Button()),
    '"top-left top-right"\n"top-left top-right"'
  )
  expect_identical(
    areas(top_left = Button(), bottom_right = Button(), merge = FALSE),
    '"top-left top-right"\n"bottom-left bottom-right"'
  )
  t <- TwoByTwoLayout(top_left = Button("A"))
  t$top_right <- Button("B")
  expect_identical(
    grid_of(kernel, t)$grid_template_areas,
    '"top-left top-right"\n"top-left top-right"'
  )
  expect_length(children_of(kernel, t), 2L)
})

test_that("a GridspecLayout is set with R's indexing", {
  kernel <- hera::local_mock_kernel()
  grid <- GridspecLayout(3, 3)
  top <- Button("Top")
  left <- Button("Left")
  main <- Textarea()
  grid[1, ] <- top
  grid[2:3, 1] <- left
  grid[-1, -1] <- main
  expect_identical(
    grid_of(kernel, grid),
    list(
      grid_template_areas = '"widget001 widget001 widget001"\n"widget002 widget003 widget003"\n"widget002 widget003 widget003"',
      grid_template_columns = "repeat(3, 1fr)",
      grid_template_rows = "repeat(3, 1fr)"
    )
  )
  expect_identical(
    last_sent(kernel, main$layout)$data$state,
    list(grid_area = "widget003")
  )
  expect_setequal(
    children_of(kernel, grid),
    c(top$model_id, left$model_id, main$model_id)
  )
  expect_identical(grid[1, 2], top)
  expect_identical(grid[2:3, 2:3], main)

  # A widget over others replaces them, and frees their other cells
  over <- Button("Over")
  grid[2, 2] <- over
  expect_identical(
    grid_of(kernel, grid)$grid_template_areas,
    '"widget001 widget001 widget001"\n"widget002 widget004 ."\n"widget002 . ."'
  )
  expect_null(grid[3, 3])
  expect_setequal(
    children_of(kernel, grid),
    c(top$model_id, left$model_id, over$model_id)
  )

  expect_snapshot(error = TRUE, {
    grid[c(1, 3), 1] <- Button()
    grid[4, 1] <- Button()
    grid[1:2, 1]
    grid[1, 1] <- "a"
    GridspecLayout(0, 2)
  })
})
