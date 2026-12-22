#' Widgets
#'
#' @description
#' A widget is an [R6][R6::R6Class] object that holds the comm of a Jupyter
#' widget model, and keeps its traits in sync with the frontend: setting
#' `widget$value` updates the frontend, and the user's changes in the frontend
#' update `widget$value`.
#'
#' `jupyter.widget.Widget` is the base class of all widgets.
#' `jupyter.widget.DOMWidget` is the base class of the widgets that show in
#' the notebook. Functions such as [IntSlider()] create them; their classes,
#' such as `jupyter.widget.IntSlider`, are generated from the ipywidgets
#' specification.
#'
#' @section Traits:
#' Each trait is an active binding: `widget$value` gets it, and
#' `widget$value <- 10` sets it and updates the frontend. Values are checked:
#' see [traits]. Traits whose name starts with `_` are read only.
#'
#' @section Methods:
#' * `$update(...)`: sets several traits at once, by name, in one message to
#'   the frontend.
#' * `$state(name = NULL)`: the value of a trait, or a list of all of them.
#' * `$keys()`: the names of the traits.
#' * `$observe(names, handler)`: calls `handler` when one of the traits in
#'   `names` changes, from R or from the frontend, with the arguments
#'   `name`, `old`, `new`, `owner` (the widget) and `type` (`"change"`). Use
#'   `...` for those it doesn't need: `function(new, ...)`. Returns a
#'   function that removes the handler, invisibly.
#' * `$on_custom(handler)`: calls `handler(content, buffers)` with the custom
#'   messages the frontend sends. Returns a function that removes it,
#'   invisibly.
#' * `$send(content, buffers = list())`: sends a custom message.
#' * `$hold_sync(code)`: runs `code`, and sends the changes it makes to the
#'   traits at the end, in one message.
#' * `$close()`: closes the widget's comm. The frontend no longer shows it.
#' * `$on_close(handler)`: calls `handler()` when the widget is closed, by R
#'   or by the frontend.
#'
#' Widgets that show in the notebook also have:
#'
#' * `$add_class(class)`, `$remove_class(class)`: adds or removes CSS classes.
#' * `$focus()`, `$blur()`: gives the widget the keyboard focus where it
#'   shows, or takes it away.
#'
#' @section Fields:
#' * `$model_id`: the id of the widget's model, that of its comm. `NULL`
#'   outside a kernel, where widgets have no frontend.
#' * `$comm`: the comm.
#'
#' @section Extending:
#' A new widget class inherits from `jupyter.widget.DOMWidget`, or from
#' another widget class, and adds its traits in its private `traits()`
#' method, extending its parent's with [traits_extend()]. Its frontend model
#' is given by the traits `_model_name`, `_model_module`,
#' `_model_module_version`, and those of its view. An active binding per
#' trait gives the usual `widget$name` interface:
#'
#' ```r
#' Counter <- R6::R6Class("Counter",
#'   inherit = jupyter.widget.DOMWidget,
#'   cloneable = FALSE,
#'   active = list(
#'     count = function(value) private$.binding("count", value)
#'   ),
#'   private = list(
#'     traits = function() traits_extend(super$traits(),
#'       `_model_name` = trait_string("CounterModel"),
#'       `_model_module` = trait_string("my-counter"),
#'       `_model_module_version` = trait_string("1.0.0"),
#'       `_view_name` = trait_string("CounterView"),
#'       `_view_module` = trait_string("my-counter"),
#'       `_view_module_version` = trait_string("1.0.0"),
#'       count = trait_int(0L, help = "The count")
#'     )
#'   )
#' )
#' ```
#'
#' @param ... Values of the widget's traits, by name.
#' @param .call The call that errors refer to.
#'
#' @examples
#' slider <- IntSlider(value = 5, min = 0, max = 10)
#' slider$value
#' slider$value <- 7
#' slider$observe("value", function(new, ...) cat("value:", new, "\n"))
#' slider$value <- 8
#'
#' @name Widget
#' @aliases jupyter.widget.Widget jupyter.widget.DOMWidget
NULL

#' @export
jupyter.widget.Widget <- R6::R6Class(
  "jupyter.widget.Widget",
  cloneable = FALSE,

  public = list(
    initialize = function(..., .call = caller_env()) {
      values <- rlang::list2(...)
      if (
        length(values) &&
          (is.null(names(values)) || any(!nzchar(names(values))))
      ) {
        cli::cli_abort("All arguments must be named.", call = .call)
      }

      private$.traits <- private$traits()
      private$.observers <- list()
      private$.custom_handlers <- list()
      private$.close_handlers <- list()

      unknown <- setdiff(names(values), names(private$.traits))
      if (length(unknown)) {
        public <- self$keys()[!startsWith(self$keys(), "_")]
        cli::cli_abort(
          c(
            "Unknown trait{?s} {.arg {unknown}}.",
            i = "{.cls {class(self)[[1]]}} has the traits {.arg {public}}."
          ),
          call = .call
        )
      }

      state <- list()
      for (name in names(private$.traits)) {
        trait <- private$.traits[[name]]
        value <- if (name %in% names(values)) {
          values[[name]]
        } else {
          trait_default(trait)
        }
        state[name] <- list(trait_check(trait, value, name, .call))
      }
      private$.state <- state

      private$.open()
    },

    update = function(...) {
      values <- rlang::list2(...)
      if (
        length(values) &&
          (is.null(names(values)) || any(!nzchar(names(values))))
      ) {
        cli::cli_abort("All arguments must be named.")
      }
      private$.set(values, call = caller_env())
      invisible(self)
    },

    state = function(name = NULL) {
      if (is.null(name)) private$.state else private$.state[[name]]
    },

    keys = function() {
      names(private$.traits)
    },

    observe = function(names, handler) {
      handler <- rlang::as_function(handler)
      id <- paste0("observer", length(private$.observers) + 1L)
      private$.observers[[id]] <- list(names = names, handler = handler)
      invisible(function() {
        private$.observers[[id]] <- NULL
        invisible(NULL)
      })
    },

    on_custom = function(handler) {
      handler <- rlang::as_function(handler)
      id <- paste0("handler", length(private$.custom_handlers) + 1L)
      private$.custom_handlers[[id]] <- handler
      invisible(function() {
        private$.custom_handlers[[id]] <- NULL
        invisible(NULL)
      })
    },

    on_close = function(handler) {
      handler <- rlang::as_function(handler)
      private$.close_handlers[[length(private$.close_handlers) + 1L]] <- handler
      invisible(self)
    },

    send = function(content, buffers = list()) {
      if (!is.null(private$.comm) && !private$.closed) {
        private$.comm$send(
          data = list(method = "custom", content = content),
          buffers = buffers
        )
      }
      invisible(self)
    },

    hold_sync = function(code) {
      outer <- is.null(private$.held)
      if (outer) {
        private$.held <- character()
        on.exit({
          held <- private$.held
          private$.held <- NULL
          private$.sync(held)
        })
      }
      force(code)
      invisible(self)
    },

    close = function() {
      if (!private$.closed) {
        private$.closed <- TRUE
        if (!is.null(private$.comm)) {
          widget_unregister(private$.comm$id)
          private$.comm$close()
        }
        private$.call_close_handlers()
      }
      invisible(self)
    },

    print = function(...) {
      cat(widget_label(self), "\n", sep = "")
      invisible(self)
    }
  ),

  active = list(
    model_id = function() {
      if (is.null(private$.comm)) NULL else private$.comm$id
    },
    comm = function() private$.comm,
    `_model_module` = function(value) private$.binding("_model_module", value),
    `_model_module_version` = function(value) {
      private$.binding("_model_module_version", value)
    },
    `_model_name` = function(value) private$.binding("_model_name", value),
    `_view_module` = function(value) private$.binding("_view_module", value),
    `_view_module_version` = function(value) {
      private$.binding("_view_module_version", value)
    },
    `_view_name` = function(value) private$.binding("_view_name", value),
    `_view_count` = function(value) private$.binding("_view_count", value)
  ),

  private = list(
    .traits = NULL,
    .state = NULL,
    .comm = NULL,
    .closed = FALSE,
    .held = NULL,
    .observers = NULL,
    .custom_handlers = NULL,
    # The header of the request of the cell that shows the widget, or else
    # that created it, where what its callbacks print, display and raise
    # shows.
    .cell = NULL,
    .showing = FALSE,
    .close_handlers = NULL,

    # The traits of the class: those of its parent, with its own.
    traits = function() {
      list(
        `_model_module` = trait_string(
          "@jupyter-widgets/base",
          help = "The namespace for the model.",
          read_only = TRUE
        ),
        `_model_module_version` = trait_string(
          "2.0.0",
          help = "A semver requirement for namespace version containing the model.",
          read_only = TRUE
        ),
        `_model_name` = trait_string(
          "WidgetModel",
          help = "Name of the model.",
          read_only = TRUE
        ),
        `_view_module` = trait_string(
          "@jupyter-widgets/base",
          allow_none = TRUE,
          read_only = TRUE
        ),
        `_view_module_version` = trait_string("2.0.0", read_only = TRUE),
        `_view_name` = trait_string(
          NULL,
          allow_none = TRUE,
          help = "Name of the view.",
          read_only = TRUE
        ),
        `_view_count` = trait_int(
          NULL,
          allow_none = TRUE,
          help = "EXPERIMENTAL: The number of views of the model displayed in the frontend. This attribute is experimental and may change or be removed in the future. None signifies that views will not be tracked. Set this to 0 to start tracking view creation/deletion."
        )
      )
    },

    # An active binding: gets the trait, or sets it.
    .binding = function(name, value) {
      if (missing(value)) {
        return(private$.state[[name]])
      }
      private$.set(rlang::set_names(list(value), name), call = NULL)
    },

    # Sets traits from R, sends them to the frontend, and notifies observers.
    .set = function(values, call = caller_env(), check_read_only = TRUE) {
      changes <- private$.assign(
        values,
        call = call,
        check_read_only = check_read_only
      )
      private$.sync(names(changes))
      private$.notify_all(changes)
      invisible(changes)
    },

    # Checks and assigns values, and returns the changes, each a list of the
    # old and new values.
    .assign = function(values, call, check_read_only = FALSE) {
      checked <- list()
      for (name in names(values)) {
        trait <- private$.traits[[name]]
        if (is.null(trait)) {
          cli::cli_abort(
            "{.cls {class(self)[[1]]}} has no trait {.arg {name}}.",
            call = call
          )
        }
        if (check_read_only && isTRUE(trait$read_only)) {
          cli::cli_abort("{.arg {name}} is read only.", call = call)
        }
        checked[name] <- list(trait_check(trait, values[[name]], name, call))
      }
      changes <- list()
      for (name in names(checked)) {
        old <- private$.state[[name]]
        new <- checked[[name]]
        if (identical(old, new)) {
          next
        }
        private$.state[name] <- list(new)
        changes[[name]] <- list(old = old, new = new)
      }
      changes
    },

    .notify_all = function(changes) {
      for (name in names(changes)) {
        private$.notify(name, changes[[name]]$old, changes[[name]]$new)
      }
    },

    # Calls the observers of a trait. Subclasses add derived values here,
    # such as the value of a selection when its index changes.
    .notify = function(name, old, new) {
      for (observer in private$.observers) {
        if (name %in% observer$names) {
          observer$handler(
            name = name,
            old = old,
            new = new,
            owner = self,
            type = "change"
          )
        }
      }
    },

    # The traits that the frontend has: all but those of trait_local().
    .synced = function() {
      local <- vapply(private$.traits, function(t) isFALSE(t$sync), TRUE)
      names(private$.traits)[!local]
    },

    # The state as JSON, all of it or some traits.
    .json_state = function(keys = private$.synced()) {
      state <- namedlist()
      for (name in keys) {
        state[name] <- list(trait_to_json(
          private$.traits[[name]],
          private$.state[[name]]
        ))
      }
      state
    },

    # Sends traits to the frontend, unless they are held by $hold_sync().
    .sync = function(names, method = "update") {
      names <- intersect(names, private$.synced())
      if (!is.null(private$.held)) {
        private$.held <- union(private$.held, names)
        return(invisible())
      }
      if (!length(names)) {
        return(invisible())
      }
      private$.send_state(private$.json_state(names), method)
    },

    .send_state = function(state, method = "update") {
      if (is.null(private$.comm) || private$.closed) {
        return(invisible())
      }
      json <- json_remove_buffers(state)
      private$.comm$send(
        data = list(
          method = method,
          state = json$state,
          buffer_paths = json$paths
        ),
        buffers = json$buffers
      )
    },

    # Runs callbacks for a message of the frontend: their output shows with
    # the widget, as no cell sent the message.
    .callback = function(message, code) {
      if (is.null(private$.cell)) {
        return(force(code))
      }
      previous <- the$request
      the$request <- message$header
      on.exit(the$request <- previous)
      hera::with_parent_header(private$.cell, code)
    },

    # The widget shows in the cell of a request, with those it contains.
    .show_in = function(cell) {
      # A widget may refer to one that contains it
      if (private$.showing) {
        return(invisible())
      }
      private$.showing <- TRUE
      on.exit(private$.showing <- FALSE)
      private$.cell <- cell
      for (value in private$.state) {
        for (child in if (is.list(value)) value else list(value)) {
          if (inherits(child, "jupyter.widget.Widget")) {
            child$.__enclos_env__$private$.show_in(cell)
          }
        }
      }
    },

    .open = function() {
      private$.cell <- request_cell()
      private$.comm <- widget_comm_new(class(self)[[1]])
      if (is.null(private$.comm)) {
        return(invisible())
      }

      private$.comm$on_message(function(message) {
        private$.handle_message(message)
      })
      private$.comm$on_close(function(message) {
        if (!private$.closed) {
          private$.closed <- TRUE
          widget_unregister(private$.comm$id)
          private$.call_close_handlers()
        }
      })

      json <- json_remove_buffers(private$.json_state())
      private$.comm$open(
        data = list(state = json$state, buffer_paths = json$paths),
        metadata = list(version = protocol_version),
        buffers = json$buffers
      )
      widget_register(self)
    },

    .handle_message = function(message) {
      data <- message$content$data
      switch(
        data$method %||% "",
        update = private$.handle_update(data, message$buffers, message),
        request_state = private$.sync(private$.synced()),
        custom = {
          private$.callback(message, {
            for (handler in private$.custom_handlers) {
              handler(data$content, message$buffers)
            }
          })
        }
      )
      invisible()
    },

    # The frontend changed traits: they are echoed, as protocol 2.1
    # requires, then assigned and observers are notified. Invalid values are
    # sent back as they are in R.
    .handle_update = function(data, buffers = list(), message = NULL) {
      state <- json_insert_buffers(data$state, data$buffer_paths, buffers)
      values <- list()
      rejected <- character()
      for (name in intersect(names(state), private$.synced())) {
        trait <- private$.traits[[name]]
        value <- tryCatch(
          trait_check(trait, trait_from_json(trait, state[[name]]), name, NULL),
          error = function(e) {
            cli::cli_warn(
              "The frontend sent an invalid {.arg {name}}: {conditionMessage(e)}"
            )
            rejected <<- c(rejected, name)
            NULL
          }
        )
        if (!name %in% rejected) {
          values[name] <- list(value)
        }
      }
      if (length(values) && isTRUE(getOption("jupyter.widgets.echo", TRUE))) {
        echo <- namedlist()
        for (name in names(values)) {
          if (isFALSE(private$.traits[[name]]$echo)) {
            next
          }
          echo[name] <- list(trait_to_json(
            private$.traits[[name]],
            values[[name]]
          ))
        }
        if (length(echo)) {
          private$.send_state(echo, method = "echo_update")
        }
      }
      changes <- private$.assign(values, call = NULL)
      private$.sync(rejected)
      private$.callback(message, private$.notify_all(changes))
    },

    .call_close_handlers = function() {
      for (handler in private$.close_handlers) {
        handler()
      }
    }
  )
)

# A widget as text, as it prints. Not a format() method: "format" is the
# name of a trait of some widgets, such as Image.
widget_label <- function(widget) {
  name <- sub("^jupyter[.]widget[.]", "", class(widget)[[1]])
  private <- widget$.__enclos_env__$private
  id <- if (private$.closed) {
    "closed"
  } else if (is.null(widget$model_id)) {
    "no frontend"
  } else {
    widget$model_id
  }
  cli::format_inline("<{name} widget> {id}")
}

# The version of the Jupyter widgets message protocol.
protocol_version <- "2.1.0"

#' @export
jupyter.widget.DOMWidget <- R6::R6Class(
  "jupyter.widget.DOMWidget",
  inherit = jupyter.widget.Widget,
  cloneable = FALSE,

  public = list(
    add_class = function(class) {
      self$`_dom_classes` <- union(self$`_dom_classes`, class)
      invisible(self)
    },
    remove_class = function(class) {
      self$`_dom_classes` <- setdiff(self$`_dom_classes`, class)
      invisible(self)
    },
    focus = function() self$send(list(do = "focus")),
    blur = function() self$send(list(do = "blur"))
  ),

  active = list(
    `_dom_classes` = function(value) private$.binding("_dom_classes", value),
    layout = function(value) private$.binding("layout", value),
    tabbable = function(value) private$.binding("tabbable", value),
    tooltip = function(value) private$.binding("tooltip", value)
  ),

  private = list(
    traits = function() {
      traits_extend(
        super$traits(),
        `_dom_classes` = trait_array(
          character(),
          items = trait_string(),
          help = "CSS classes applied to widget DOM element"
        ),
        layout = trait_widget("jupyter.widget.Layout", default = function() {
          Layout()
        }),
        tabbable = trait_bool(
          NULL,
          allow_none = TRUE,
          help = "Is widget tabbable?"
        ),
        tooltip = trait_string(
          NULL,
          allow_none = TRUE,
          help = "A tooltip caption."
        )
      )
    }
  )
)

#' Extend traits
#'
#' Adds traits to those of a parent class, or replaces them, in the private
#' `traits()` method of a widget class. See [Widget].
#'
#' @param traits The traits of the parent class, `super$traits()`.
#' @param ... Traits, by name.
#'
#' @returns A named list of traits.
#'
#' @export
traits_extend <- function(traits, ...) {
  new <- rlang::list2(...)
  if (!all(vapply(new, is_trait, TRUE))) {
    cli::cli_abort("{.arg ...} must be traits.")
  }
  traits[names(new)] <- new
  traits
}
