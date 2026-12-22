#' Media widgets
#'
#' @description
#' [Image()], [Audio()] and [Video()] show media from a file, a URL or a raw
#' vector:
#'
#' * **A file** is read by R, where the kernel runs, and its content is sent to
#'   the page.
#' * **A URL**, that starts with `http://`, `https://` or `data:`, is loaded by
#'   the page.
#'
#' Setting `$value` later works the same, and shows the new media.
#'
#' `$value` is always a raw vector: the content, or the URL as bytes when
#' `$format` is `"url"`.
#'
#' @param value The path of a file, a URL, or a raw vector.
#' @param format The format of the media, the second part of its MIME type,
#'   such as `"png"` or `"mpeg"`, or `"url"`. By default, it is that of the
#'   file's extension, and otherwise `"png"` for images, `"mp3"` for audio and
#'   `"mp4"` for videos.
#' @param ... Other traits, by name.
#' @param .call The call that errors refer to.
#'
#' @examples
#' logo <- Image(file.path(R.home("doc"), "html", "logo.jpg"), width = "100")
#' logo$format
#'
#' logo$value <- "https://www.r-project.org/Rlogo.png"
#' logo$format
#'
#' @name Media
#' @aliases jupyter.widget.Media
NULL

#' @rdname Media
#' @format NULL
#' @usage NULL
#' @export
jupyter.widget.Media <- R6::R6Class(
  "jupyter.widget.Media",
  inherit = jupyter.widget.DOMWidget,
  cloneable = FALSE,

  public = list(
    initialize = function(..., .call = caller_env()) {
      values <- media_values(rlang::list2(...), call = .call)
      if (is.null(values$format)) {
        values$format <- NULL
      }
      rlang::inject(super$initialize(!!!values, .call = .call))
    }
  ),

  private = list(
    .set = function(values, call = caller_env(), ...) {
      given <- "format" %in% names(values)
      values <- media_values(values, call = call)
      # From a URL to a raw vector
      if (
        !given &&
          is.raw(values$value) &&
          is.null(values$format) &&
          identical(self$format, "url")
      ) {
        values$format <- trait_default(private$.traits$format)
      }
      super$.set(values, call = call, ...)
    }
  )
)

# The value as a raw vector, with the format of the file or URL it was, unless
# a format is given.
media_values <- function(values, call) {
  value <- values$value
  if (!is.character(value)) {
    return(values)
  }
  if (length(value) != 1L || is.na(value)) {
    cli::cli_abort("{.arg value} must be one file or URL.", call = call)
  }
  if (grepl("^(https?://|data:)", value)) {
    values$value <- charToRaw(enc2utf8(value))
    format <- "url"
  } else if (file.exists(value) && !dir.exists(value)) {
    values$value <- readBin(value, "raw", file.size(value))
    format <- media_format(value)
  } else {
    cli::cli_abort("{.arg value}: no file {.file {value}}.", call = call)
  }
  if (is.null(values$format)) {
    # Nothing for an extension that isn't known
    values$format <- format
  }
  values
}

# The second part of the MIME type of a file, from its extension.
media_format <- function(file) {
  extension <- tolower(tools::file_ext(file))
  formats <- c(
    apng = "apng",
    avif = "avif",
    bmp = "bmp",
    gif = "gif",
    jpeg = "jpeg",
    jpg = "jpeg",
    png = "png",
    svg = "svg+xml",
    webp = "webp",
    aac = "aac",
    flac = "flac",
    m4a = "mp4",
    mp3 = "mpeg",
    oga = "ogg",
    wav = "wav",
    m4v = "mp4",
    mov = "quicktime",
    mp4 = "mp4",
    ogg = "ogg",
    ogv = "ogg",
    weba = "webm",
    webm = "webm"
  )
  if (extension %in% names(formats)) formats[[extension]]
}
