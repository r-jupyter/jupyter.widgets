# Layout templates, ported from ipywidgets' widget_templates.py: grids of
# widgets that need no model of their own. They are GridBox widgets whose
# areas, the widgets in them, are local traits: the frontend gets the
# children and the CSS grid of the layout, computed from them.

layout_properties <- c(
  "grid_gap",
  "justify_content",
  "align_items",
  "width",
  "height"
)

#' Layout templates
#'
#' @description
#' Grids of widgets, as ipywidgets' layout templates, made with CSS grids:
#'
#' * `AppLayout()`: a header, a footer, and between them a left sidebar, a
#'   center and a right sidebar.
#' * `TwoByTwoLayout()`: four widgets in two rows of two.
#' * `GridspecLayout()`: a grid of `n_rows` by `n_columns`, whose areas are
#'   set with R's indexing: `grid[1, ] <- widget`, `grid[2:3, 1] <- widget`.
#'   `grid[i, j]` is the widget in that area.
#'
#' The areas are fields, active bindings: `app$header <- Button("Home")`
#' updates the layout. With `merge = TRUE`, the default, empty areas are
#' taken by their neighbours. A `GridspecLayout()` widget set over others
#' replaces them.
#'
#' @param header,footer,left_sidebar,center,right_sidebar The widgets of the
#'   areas of an `AppLayout()`, or `NULL` for none.
#' @param top_left,top_right,bottom_left,bottom_right The widgets of the
#'   areas of a `TwoByTwoLayout()`, or `NULL` for none.
#' @param n_rows,n_columns The numbers of rows and columns of the grid.
#' @param pane_widths,pane_heights The widths of the left sidebar, the center
#'   and the right sidebar, and the heights of the header, the middle row and
#'   the footer: numbers, fractions of the space (`c(1, 2, 1)`), or CSS sizes
#'   in `fr`, `px` or `%` (`c("200px", "1fr", "20%")`).
#' @param merge Whether empty areas are merged with their neighbours.
#' @param grid_gap,justify_content,align_items,width,height CSS properties of
#'   the grid: the gap between areas (`"10px"`), how areas are placed (one of
#'   `"flex-start"`, `"flex-end"`, `"center"`, `"space-between"`,
#'   `"space-around"`), how widgets are aligned in their areas (one of
#'   `"top"`, `"bottom"`, `"flex-start"`, `"flex-end"`, `"center"`,
#'   `"baseline"`, `"stretch"`), its width and height (`"300px"`).
#' @param layout A [Layout()], or `NULL` for a new one.
#' @param ... Other traits, by name.
#'
#' @returns A `jupyter.widget.AppLayout`, `jupyter.widget.TwoByTwoLayout` or
#'   `jupyter.widget.GridspecLayout` widget, a [GridBox()].
#'
#' @examples
#' AppLayout(
#'   header = Button("Header"),
#'   center = Textarea(),
#'   footer = Label("Footer"),
#'   pane_heights = c("40px", 1, "40px")
#' )
#'
#' TwoByTwoLayout(top_left = Button("A"), bottom_right = Button("B"))
#'
#' grid <- GridspecLayout(3, 3, height = "300px")
#' grid[1, ] <- Button("Top")
#' grid[2:3, 1] <- Button("Left")
#' grid[2:3, 2:3] <- Textarea()
#' grid[1, 2]
#'
#' @export
AppLayout <- function(
  header = NULL,
  left_sidebar = NULL,
  center = NULL,
  right_sidebar = NULL,
  footer = NULL,
  pane_widths = c(1, 2, 1),
  pane_heights = c(1, 3, 1),
  merge = TRUE,
  grid_gap = NULL,
  justify_content = NULL,
  align_items = NULL,
  width = NULL,
  height = NULL,
  layout = NULL,
  ...
) {
  jupyter.widget.AppLayout$new(
    header = header,
    left_sidebar = left_sidebar,
    center = center,
    right_sidebar = right_sidebar,
    footer = footer,
    pane_widths = pane_widths,
    pane_heights = pane_heights,
    merge = merge,
    grid_gap = grid_gap,
    justify_content = justify_content,
    align_items = align_items,
    width = width,
    height = height,
    layout = layout,
    ...,
    .call = current_env()
  )
}

#' @rdname AppLayout
#' @export
TwoByTwoLayout <- function(
  top_left = NULL,
  top_right = NULL,
  bottom_left = NULL,
  bottom_right = NULL,
  merge = TRUE,
  grid_gap = NULL,
  justify_content = NULL,
  align_items = NULL,
  width = NULL,
  height = NULL,
  layout = NULL,
  ...
) {
  jupyter.widget.TwoByTwoLayout$new(
    top_left = top_left,
    top_right = top_right,
    bottom_left = bottom_left,
    bottom_right = bottom_right,
    merge = merge,
    grid_gap = grid_gap,
    justify_content = justify_content,
    align_items = align_items,
    width = width,
    height = height,
    layout = layout,
    ...,
    .call = current_env()
  )
}

#' @rdname AppLayout
#' @export
GridspecLayout <- function(
  n_rows,
  n_columns,
  grid_gap = NULL,
  justify_content = NULL,
  align_items = NULL,
  width = NULL,
  height = NULL,
  layout = NULL,
  ...
) {
  jupyter.widget.GridspecLayout$new(
    n_rows = n_rows,
    n_columns = n_columns,
    grid_gap = grid_gap,
    justify_content = justify_content,
    align_items = align_items,
    width = width,
    height = height,
    layout = layout,
    ...,
    .call = current_env()
  )
}

# The CSS properties of templates, which they give to their layout, as
# ipywidgets' LayoutProperties. Subclasses compute the grid in
# `.update_layout()`, before the comm opens, then when their areas change.
#' @rdname AppLayout
#' @format NULL
#' @usage NULL
#' @export
jupyter.widget.LayoutTemplate <- R6::R6Class(
  "jupyter.widget.LayoutTemplate",
  inherit = jupyter.widget.GridBox,
  cloneable = FALSE,
  public = list(
    initialize = function(..., .call = caller_env()) {
      super$initialize(..., .call = .call)
      self$observe(layout_properties, function(name, new, ...) {
        private$.delegate(name, new)
      })
      self$observe(private$.areas(), function(...) private$.update_layout())
    }
  ),
  active = list(
    grid_gap = function(value) private$.binding("grid_gap", value),
    justify_content = function(value) {
      private$.binding("justify_content", value)
    },
    align_items = function(value) private$.binding("align_items", value),
    width = function(value) private$.binding("width", value),
    height = function(value) private$.binding("height", value)
  ),
  private = list(
    traits = function() {
      traits_extend(
        super$traits(),
        grid_gap = trait_local(trait_string(
          NULL,
          allow_none = TRUE,
          help = "The grid-gap CSS attribute."
        )),
        justify_content = trait_local(trait_string(
          NULL,
          enum = c(
            "flex-start",
            "flex-end",
            "center",
            "space-between",
            "space-around"
          ),
          allow_none = TRUE,
          help = "The justify-content CSS attribute."
        )),
        align_items = trait_local(trait_string(
          NULL,
          enum = c(
            "top",
            "bottom",
            "flex-start",
            "flex-end",
            "center",
            "baseline",
            "stretch"
          ),
          allow_none = TRUE,
          help = "The align-items CSS attribute."
        )),
        width = trait_local(trait_string(
          NULL,
          allow_none = TRUE,
          help = "The width CSS attribute."
        )),
        height = trait_local(trait_string(
          NULL,
          allow_none = TRUE,
          help = "The height CSS attribute."
        ))
      )
    },

    # The traits whose change updates the grid.
    .areas = function() character(),

    .delegate = function(name, value) {
      if (identical(name, "align_items") && !is.null(value)) {
        value <- switch(value, top = "flex-start", bottom = "flex-end", value)
      }
      self$layout$update(!!name := value)
    },

    .update_layout = function() invisible(),

    # The grid is computed before the comm opens, so that the frontend gets
    # it with the widget.
    .open = function() {
      for (name in layout_properties) {
        value <- private$.state[[name]]
        if (!is.null(value)) {
          private$.delegate(name, value)
        }
      }
      private$.update_layout()
      super$.open()
    },

    # Gives the CSS grid to the layout, and the widgets to the children.
    .set_grid = function(areas, columns, rows, children) {
      css <- paste0(
        '"',
        vapply(areas, paste, "", collapse = " "),
        '"',
        collapse = "\n"
      )
      self$layout$update(
        grid_template_columns = paste(columns, collapse = " "),
        grid_template_rows = paste(rows, collapse = " "),
        grid_template_areas = css
      )
      self$children <- unname(children)
    }
  )
)

# The widgets of the areas: DOM widgets, which have a layout to say which
# area they are in.
trait_area <- function(help) {
  trait_local(trait_widget(
    "jupyter.widget.DOMWidget",
    allow_none = TRUE,
    help = help
  ))
}

# Sizes of panes, as CSS: numbers are fractions of the space.
trait_pane_sizes <- function(default, help) {
  trait_local(new_trait(
    "array",
    default = default,
    help = help,
    check = function(value, arg, call) pane_sizes(value, arg, call)
  ))
}

pane_sizes <- function(x, arg, call) {
  if (is.numeric(x) && length(x) == 3L && !anyNA(x) && all(x >= 0)) {
    return(paste0(as.character(x), "fr"))
  }
  if (is.character(x) && length(x) == 3L && !anyNA(x)) {
    css <- grepl("^[0-9]+[.]?[0-9]*(px|fr|%)$", x)
    number <- grepl("^[0-9]+[.]?[0-9]*$", x)
    if (all(css | number)) {
      x[number] <- paste0(x[number], "fr")
      return(x)
    }
  }
  cli::cli_abort(
    c(
      "{.arg {arg}} must be 3 sizes.",
      i = "Numbers, fractions of the space, such as {.code c(1, 2, 1)}, or sizes in {.code fr}, {.code px} or {.code %}, such as {.code c(\"200px\", \"1fr\", \"20%\")}."
    ),
    call = call
  )
}

#' @rdname AppLayout
#' @format NULL
#' @usage NULL
#' @export
jupyter.widget.AppLayout <- R6::R6Class(
  "jupyter.widget.AppLayout",
  inherit = jupyter.widget.LayoutTemplate,
  cloneable = FALSE,
  active = list(
    header = function(value) private$.binding("header", value),
    footer = function(value) private$.binding("footer", value),
    left_sidebar = function(value) private$.binding("left_sidebar", value),
    right_sidebar = function(value) private$.binding("right_sidebar", value),
    center = function(value) private$.binding("center", value),
    pane_widths = function(value) private$.binding("pane_widths", value),
    pane_heights = function(value) private$.binding("pane_heights", value),
    merge = function(value) private$.binding("merge", value)
  ),
  private = list(
    traits = function() {
      traits_extend(
        super$traits(),
        header = trait_area("The widget of the header."),
        footer = trait_area("The widget of the footer."),
        left_sidebar = trait_area("The widget of the left sidebar."),
        right_sidebar = trait_area("The widget of the right sidebar."),
        center = trait_area("The widget of the center."),
        pane_widths = trait_pane_sizes(
          c("1fr", "2fr", "1fr"),
          "The widths of the left sidebar, the center and the right sidebar."
        ),
        pane_heights = trait_pane_sizes(
          c("1fr", "3fr", "1fr"),
          "The heights of the header, the middle row and the footer."
        ),
        merge = trait_local(trait_bool(
          TRUE,
          help = "Whether empty areas are merged with their neighbours."
        ))
      )
    },

    .areas = function() {
      c(
        "header",
        "footer",
        "left_sidebar",
        "right_sidebar",
        "center",
        "merge",
        "pane_widths",
        "pane_heights"
      )
    },

    # As AppLayout._update_layout() in ipywidgets.
    .update_layout = function() {
      state <- private$.state
      areas <- list(
        rep("header", 3L),
        c("left-sidebar", "center", "right-sidebar"),
        rep("footer", 3L)
      )
      columns <- state$pane_widths
      rows <- state$pane_heights
      children <- Filter(
        Negate(is.null),
        list(
          header = state$header,
          footer = state$footer,
          `left-sidebar` = state$left_sidebar,
          `right-sidebar` = state$right_sidebar,
          center = state$center
        )
      )
      if (!length(children)) {
        self$children <- list()
        return(invisible())
      }
      for (position in names(children)) {
        children[[position]]$layout$grid_area <- position
      }

      if (state$merge) {
        if (length(children) == 1L) {
          areas <- rep(list(rep(names(children), 3L)), 3L)
        } else {
          if (is.null(state$center)) {
            areas <- lapply(areas, function(row) row[-2L])
            columns <- columns[-2L]
          }
          if (is.null(state$left_sidebar)) {
            areas[[2L]][1L] <- areas[[2L]][2L]
          }
          if (is.null(state$right_sidebar)) {
            n <- length(areas[[2L]])
            areas[[2L]][n] <- areas[[2L]][n - 1L]
          }
          if (
            is.null(state$left_sidebar) &&
              is.null(state$right_sidebar) &&
              is.null(state$center)
          ) {
            areas <- list("header", "footer")
            columns <- "1fr"
            rows <- c("1fr", "1fr")
          }
          if (is.null(state$header)) {
            areas <- areas[-1L]
            rows <- rows[-1L]
          }
          if (is.null(state$footer)) {
            areas <- areas[-length(areas)]
            rows <- rows[-length(rows)]
          }
        }
      }
      private$.set_grid(areas, columns, rows, children)
    }
  )
)

#' @rdname AppLayout
#' @format NULL
#' @usage NULL
#' @export
jupyter.widget.TwoByTwoLayout <- R6::R6Class(
  "jupyter.widget.TwoByTwoLayout",
  inherit = jupyter.widget.LayoutTemplate,
  cloneable = FALSE,
  active = list(
    top_left = function(value) private$.binding("top_left", value),
    top_right = function(value) private$.binding("top_right", value),
    bottom_left = function(value) private$.binding("bottom_left", value),
    bottom_right = function(value) private$.binding("bottom_right", value),
    merge = function(value) private$.binding("merge", value)
  ),
  private = list(
    traits = function() {
      traits_extend(
        super$traits(),
        top_left = trait_area("The widget at the top left."),
        top_right = trait_area("The widget at the top right."),
        bottom_left = trait_area("The widget at the bottom left."),
        bottom_right = trait_area("The widget at the bottom right."),
        merge = trait_local(trait_bool(
          TRUE,
          help = "Whether empty areas are merged with their neighbours."
        ))
      )
    },

    .areas = function() {
      c("top_left", "bottom_left", "top_right", "bottom_right", "merge")
    },

    # As TwoByTwoLayout._update_layout() in ipywidgets.
    .update_layout = function() {
      state <- private$.state
      areas <- list(
        c("top-left", "top-right"),
        c("bottom-left", "bottom-right")
      )
      children <- Filter(
        Negate(is.null),
        list(
          `top-left` = state$top_left,
          `top-right` = state$top_right,
          `bottom-left` = state$bottom_left,
          `bottom-right` = state$bottom_right
        )
      )
      if (!length(children)) {
        self$children <- list()
        return(invisible())
      }
      for (position in names(children)) {
        children[[position]]$layout$grid_area <- position
      }

      if (state$merge) {
        if (length(children) == 1L) {
          areas <- rep(list(rep(names(children), 2L)), 2L)
        } else {
          sides <- c("left", "right")
          for (i in 1:2) {
            top <- children[[paste0("top-", sides[[i]])]]
            bottom <- children[[paste0("bottom-", sides[[i]])]]
            neighbour <- 3L - i
            if (is.null(top) && is.null(bottom)) {
              areas[[1L]][i] <- areas[[1L]][neighbour]
              areas[[2L]][i] <- areas[[2L]][neighbour]
            } else if (is.null(top)) {
              areas[[1L]][i] <- areas[[2L]][i]
            } else if (is.null(bottom)) {
              areas[[2L]][i] <- areas[[1L]][i]
            }
          }
        }
      }
      private$.set_grid(areas, c("1fr", "1fr"), c("1fr", "1fr"), children)
    }
  )
)

#' @rdname AppLayout
#' @format NULL
#' @usage NULL
#' @export
jupyter.widget.GridspecLayout <- R6::R6Class(
  "jupyter.widget.GridspecLayout",
  inherit = jupyter.widget.LayoutTemplate,
  cloneable = FALSE,
  public = list(
    # The widget set in rows `i` and columns `j`, all of them when `NULL`,
    # replacing those there.
    set = function(i = NULL, j = NULL, value) {
      if (!inherits(value, "jupyter.widget.DOMWidget")) {
        cli::cli_abort(
          "Can't put {.obj_type_friendly {value}} in a grid: it takes widgets.",
          call = NULL
        )
      }
      cells <- private$.cells(i, j)
      private$.count <- private$.count + 1L
      id <- sprintf("widget%03d", private$.count)
      value$layout$grid_area <- id

      replaced <- setdiff(
        unique(as.vector(private$.grid[cells$rows, cells$columns])),
        "."
      )
      for (old in replaced) {
        # The cells of a replaced widget are emptied, so that areas stay
        # rectangles, as CSS grids need.
        private$.grid[private$.grid == old] <- "."
        private$.widgets[[old]] <- NULL
      }
      private$.grid[cells$rows, cells$columns] <- id
      private$.widgets[[id]] <- value
      private$.update_layout()
      invisible(self)
    },

    # The widget in rows `i` and columns `j`, or NULL if there is none.
    get = function(i = NULL, j = NULL) {
      cells <- private$.cells(i, j)
      ids <- unique(as.vector(private$.grid[cells$rows, cells$columns]))
      if (length(ids) > 1L) {
        cli::cli_abort(
          "These cells have several widgets: they can be taken one at a time.",
          call = NULL
        )
      }
      if (identical(ids, ".")) NULL else private$.widgets[[ids]]
    }
  ),
  active = list(
    n_rows = function(value) private$.binding("n_rows", value),
    n_columns = function(value) private$.binding("n_columns", value)
  ),
  private = list(
    .grid = NULL,
    .widgets = list(),
    .count = 0L,

    traits = function() {
      positive <- function(value, arg, call) {
        if (!rlang::is_integerish(value, n = 1L) || value < 1) {
          cli::cli_abort(
            "{.arg {arg}} must be a positive whole number.",
            call = call
          )
        }
        as.integer(value)
      }
      traits_extend(
        super$traits(),
        n_rows = trait_local(new_trait(
          "int",
          default = 1L,
          read_only = TRUE,
          check = positive,
          help = "The number of rows of the grid."
        )),
        n_columns = trait_local(new_trait(
          "int",
          default = 1L,
          read_only = TRUE,
          check = positive,
          help = "The number of columns of the grid."
        ))
      )
    },

    # Rows and columns, from R's indices: a rectangle of cells.
    .cells = function(i, j) {
      list(
        rows = grid_indices(i, private$.state$n_rows, "rows"),
        columns = grid_indices(j, private$.state$n_columns, "columns")
      )
    },

    .update_layout = function() {
      if (is.null(private$.grid)) {
        private$.grid <- matrix(
          ".",
          private$.state$n_rows,
          private$.state$n_columns
        )
      }
      private$.set_grid(
        lapply(seq_len(nrow(private$.grid)), function(i) private$.grid[i, ]),
        sprintf("repeat(%d, 1fr)", private$.state$n_columns),
        sprintf("repeat(%d, 1fr)", private$.state$n_rows),
        private$.widgets
      )
    }
  )
)

# R's indices of rows or columns, which must give a range: `1`, `2:3`, or
# all of them when NULL, as when missing in `grid[1, ]`.
grid_indices <- function(index, n, what) {
  all <- seq_len(n)
  if (is.null(index)) {
    return(all)
  }
  out <- tryCatch(all[index], error = function(e) NA_integer_)
  if (
    !length(out) ||
      anyNA(out) ||
      anyDuplicated(out) ||
      any(diff(sort(out)) != 1L)
  ) {
    cli::cli_abort(
      "The {what} of a grid of {n} {what} must be a range, such as {.code 1} or {.code 2:{n}}.",
      call = NULL
    )
  }
  sort(out)
}

#' @export
`[<-.jupyter.widget.GridspecLayout` <- function(x, i, j, value) {
  x$set(if (!missing(i)) i, if (!missing(j)) j, value)
  x
}

#' @export
`[.jupyter.widget.GridspecLayout` <- function(x, i, j) {
  x$get(if (!missing(i)) i, if (!missing(j)) j)
}
