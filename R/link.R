#' Link traits of widgets in R
#'
#' @description
#' `link()` keeps two traits in sync, both ways, and `dlink()` copies the
#' source trait to the target, through R: unlike [jslink()], the values go
#' through the kernel, where `dlink()` can transform them. Both set the
#' target from the source at once.
#'
#' @param source,target A list of a widget and the name of one of its traits.
#' @param transform,transform_back Functions of a value of the source, that
#'   return a value for the target, and the other way.
#'
#' @returns A link, invisibly: call its `$unlink()` method to stop.
#'
#' @examples
#' celsius <- FloatText(value = 20)
#' fahrenheit <- FloatText()
#' dlink(list(celsius, "value"), list(fahrenheit, "value"), function(x) x * 9 / 5 + 32)
#' fahrenheit$value
#'
#' @rdname link_traits
#' @export
link <- function(
  source,
  target,
  transform = identity,
  transform_back = identity
) {
  source <- link_end(source, caller_env())
  target <- link_end(target, caller_env())
  transform <- rlang::as_function(transform)
  transform_back <- rlang::as_function(transform_back)
  busy <- FALSE
  copy <- function(from, to, fun) {
    function(new, ...) {
      if (busy) {
        return(invisible())
      }
      busy <<- TRUE
      on.exit(busy <<- FALSE)
      to[[1]]$update(!!to[[2]] := fun(new))
    }
  }
  copy(source, target, transform)(source[[1]]$state(source[[2]]))
  removes <- list(
    source[[1]]$observe(source[[2]], copy(source, target, transform)),
    target[[1]]$observe(target[[2]], copy(target, source, transform_back))
  )
  new_link(removes)
}

#' @rdname link_traits
#' @export
dlink <- function(source, target, transform = identity) {
  source <- link_end(source, caller_env())
  target <- link_end(target, caller_env())
  transform <- rlang::as_function(transform)
  update <- function(new, ...) {
    target[[1]]$update(!!target[[2]] := transform(new))
  }
  update(source[[1]]$state(source[[2]]))
  new_link(list(source[[1]]$observe(source[[2]], update)))
}

new_link <- function(removes) {
  force(removes)
  link <- new.env(parent = emptyenv())
  link$unlink <- function() {
    for (remove in removes) {
      remove()
    }
    invisible(NULL)
  }
  invisible(structure(link, class = "jupyter_widgets_link"))
}

#' @export
print.jupyter_widgets_link <- function(x, ...) {
  cat("<link>\n")
  invisible(x)
}
