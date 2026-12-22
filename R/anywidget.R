#' Widgets from a JavaScript module
#'
#' @description
#' `anywidget()` makes a widget from a JavaScript module and the traits it
#' shares with R, without a JupyterLab extension of its own: the module can be
#' a file of an R package, or a string in a notebook. It is
#' [anywidget](https://anywidget.dev) for R: modules written for its Python
#' package work unchanged.
#'
#' The frontend needs anywidget's own extension, for all such widgets: the
#' Python package `anywidget`, installed where JupyterLab is.
#'
#' @section The module:
#' Its default export has a `render()` function, called for each view with
#' the `model`, whose traits it gets, sets and observes, and `el`, the element
#' to fill:
#'
#' ```js
#' function render({ model, el }) {
#'   const button = document.createElement("button");
#'   const update = () => { button.textContent = model.get("count"); };
#'   button.addEventListener("click", () => {
#'     model.set("count", model.get("count") + 1);
#'     model.save_changes();
#'   });
#'   model.on("change:count", update);
#'   update();
#'   el.append(button);
#' }
#' export default { render };
#' ```
#'
#' The article
#' [Your own widgets with anywidget](https://r-jupyter.github.io/jupyter.widgets/articles/anywidget.html)
#' writes one step by step. See
#' [anywidget's documentation](https://anywidget.dev/en/afm/) for the rest.
#'
#' @section In a package:
#' Put the module in `inst/`, and write a function for the widget:
#'
#' ```r
#' counter <- function(count = 0L) {
#'   anywidget(
#'     esm = system.file("counter.js", package = "mypackage"),
#'     count = trait_int(count)
#'   )
#' }
#' ```
#'
#' @section Methods:
#' The widget has those of every [Widget], and:
#'
#' * `$reload()`: reads the files of `esm` and `css` again, and updates the
#'   widget where it shows, keeping its state. Use it while writing them.
#' * `$on_command(name, handler)`: answers the module's
#'   `experimental.invoke(name, message)` with the value of
#'   `handler(message, buffers)`. Returns a function that removes the handler,
#'   invisibly. anywidget calls this feature experimental, and waits 3
#'   seconds for the answer by default.
#'
#' @param esm The JavaScript module: the path of a `.js` or `.mjs` file, its
#'   URL, or its source.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> The traits, by name. Each
#'   is one of the [traits], such as `trait_int(0L)`, or a value, which makes
#'   a trait that takes any value. `layout`, `tooltip` and the other traits of
#'   all widgets take a value.
#' @param css The style: the path of a `.css` file, its URL, or its source.
#'
#' @returns A widget, of class `jupyter.widget.AnyWidget`. Its traits are its
#'   fields: `widget$count`.
#'
#' @examples
#' counter <- anywidget(
#'   esm = "
#'     function render({ model, el }) {
#'       const button = document.createElement('button');
#'       const update = () => { button.textContent = model.get('count'); };
#'       button.addEventListener('click', () => {
#'         model.set('count', model.get('count') + 1);
#'         model.save_changes();
#'       });
#'       model.on('change:count', update);
#'       update();
#'       el.append(button);
#'     }
#'     export default { render };
#'   ",
#'   count = trait_int(0L)
#' )
#' counter$observe("count", function(new, ...) cat("count:", new, "\n"))
#' counter$count <- 5
#'
#' @export
anywidget <- function(esm, ..., css = NULL) {
  args <- rlang::list2(...)
  if (!rlang::is_dictionaryish(args)) {
    cli::cli_abort("The traits in {.arg ...} must have unique names.")
  }
  jupyter.widget.AnyWidget$new(
    esm = esm,
    css = css,
    args = args,
    .call = current_env()
  )
}

#' @rdname anywidget
#' @format NULL
#' @usage NULL
#' @export
jupyter.widget.AnyWidget <- R6::R6Class(
  "jupyter.widget.AnyWidget",
  inherit = jupyter.widget.DOMWidget,
  cloneable = FALSE,
  # The fields of the traits are added to each widget, which is then locked.
  lock_objects = FALSE,

  public = list(
    initialize = function(
      esm,
      css = NULL,
      args = list(),
      .call = caller_env()
    ) {
      private$.sources <- list(esm = esm, css = css)
      code <- private$.read(.call)

      common <- names(super$traits())
      is_value <- names(args) %in% common
      values <- args[is_value]
      own <- args[!is_value]
      names <- as.character(names(own))
      reserved <- names[
        startsWith(names, "_") | names %in% c(names(self), names(private))
      ]
      if (length(reserved)) {
        cli::cli_abort(
          c(
            "A trait can't be named {.or {.arg {reserved}}}.",
            i = "Widgets have methods and fields of these names, and those that start with {.code _} are anywidget's."
          ),
          call = .call
        )
      }
      private$.own <- lapply(own, function(x) {
        if (is_trait(x)) x else trait_any(x)
      })

      for (name in names) {
        makeActiveBinding(name, private$.field(name), self)
      }
      lockEnvironment(self)

      rlang::inject(super$initialize(
        !!!values,
        `_esm` = code$esm,
        `_css` = code$css,
        `_anywidget_id` = private$.id(),
        .call = .call
      ))
    },

    reload = function() {
      code <- private$.read(caller_env())
      private$.set(
        list(`_esm` = code$esm, `_css` = code$css),
        check_read_only = FALSE
      )
      invisible(self)
    },

    on_command = function(name, handler) {
      handler <- rlang::as_function(handler)
      self$on_custom(function(content, buffers) {
        if (
          !identical(content$kind, "anywidget-command") ||
            !identical(content$name, name)
        ) {
          return()
        }
        self$send(list(
          id = content$id,
          kind = "anywidget-command-response",
          response = json_any(handler(content$msg, buffers))
        ))
      })
    }
  ),

  private = list(
    # What `esm` and `css` were given as, for $reload().
    .sources = NULL,
    # The traits given to anywidget().
    .own = NULL,

    traits = function() {
      rlang::inject(traits_extend(
        super$traits(),
        `_model_name` = trait_string("AnyModel", read_only = TRUE),
        `_model_module` = trait_string("anywidget", read_only = TRUE),
        `_model_module_version` = trait_string(
          anywidget_version,
          read_only = TRUE
        ),
        `_view_name` = trait_string("AnyView", read_only = TRUE),
        `_view_module` = trait_string("anywidget", read_only = TRUE),
        `_view_module_version` = trait_string(
          anywidget_version,
          read_only = TRUE
        ),
        `_esm` = trait_string("", read_only = TRUE),
        `_css` = trait_string("", read_only = TRUE),
        `_anywidget_id` = trait_string("", read_only = TRUE),
        !!!private$.own
      ))
    },

    .field = function(name) {
      force(name)
      function(value) private$.binding(name, value)
    },

    .read = function(call) {
      list(
        esm = read_module(private$.sources$esm, c("js", "mjs"), "esm", call),
        css = if (is.null(private$.sources$css)) {
          ""
        } else {
          read_module(private$.sources$css, "css", "css", call)
        }
      )
    },

    # The page has one style by id: the same for the widgets of a module, also
    # after $reload(), and another for other modules.
    .id = function() {
      paste0("jupyter.widgets.", rlang::hash(private$.sources))
    }
  )
)

# The versions of anywidget's extension that the widgets work with: the first
# whose modules have a default export.
anywidget_version <- ">=0.9.0"

# The source of a module: of a file, by its extension, or as it is. URLs too
# are left as they are: the frontend loads them.
read_module <- function(x, extensions, arg, call) {
  if (!is.character(x) || !length(x) || anyNA(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a file, a URL or source code, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  if (identical(as.character(x), "")) {
    cli::cli_abort(
      c(
        "{.arg {arg}} is empty.",
        i = "{.fn system.file} gives an empty string for a file it doesn't find."
      ),
      call = call
    )
  }
  is_file <- length(x) == 1L &&
    !grepl("\n", x, fixed = TRUE) &&
    !grepl("^https?://", x) &&
    tolower(tools::file_ext(x)) %in% extensions
  if (!is_file) {
    return(paste(enc2utf8(as.character(x)), collapse = "\n"))
  }
  if (!file.exists(x)) {
    cli::cli_abort("{.arg {arg}}: no file {.file {x}}.", call = call)
  }
  paste(readLines(x, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}
