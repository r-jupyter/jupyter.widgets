# Generates R/generated.R, the widget classes, from ipywidgets' widget model
# specification, with jupyter.widgets.generate:
#
#   pak::pak("r-jupyter/jupyter.widgets.generate")
#   Rscript data-raw/generate.R
#
# then document the package. The specs below say what the specification
# doesn't: which hand-written classes some widgets extend, and better types
# for a few traits.

library(jupyter.widgets.generate)

selection <- function(inherit) {
  widget_spec(
    inherit = inherit,
    formals = c("options", "value"),
    extra = c(options = "character()", value = "NULL", label = "NULL"),
    defaults = c(index = "NULL"),
    exclude = "_options_labels",
    inherit_params = "Selection"
  )
}

range_value <- function(type, default) {
  sprintf(
    'trait_array(%s, items = %s(), length = 2L, help = "Tuple of (lower, upper) bounds")',
    default,
    type
  )
}

media <- function() {
  widget_spec(
    inherit = "jupyter.widget.Media",
    formals = c("value", "format"),
    extra = c(value = "raw()", format = "NULL"),
    inherit_params = "Media"
  )
}

naive_datetime <- 'trait_datetime(naive = TRUE)'

specs <- list(
  ButtonModel = widget_spec(inherit = "jupyter.widget.ButtonBase"),
  OutputModel = widget_spec(
    inherit = "jupyter.widget.OutputBase",
    traits = c(
      outputs = 'trait_outputs(help = "The output messages synced from the frontend.")'
    )
  ),

  DropdownModel = selection("jupyter.widget.Selection"),
  RadioButtonsModel = selection("jupyter.widget.Selection"),
  SelectModel = selection("jupyter.widget.Selection"),
  SelectionSliderModel = selection("jupyter.widget.Selection"),
  ToggleButtonsModel = selection("jupyter.widget.Selection"),
  SelectMultipleModel = selection("jupyter.widget.MultipleSelection"),
  SelectionRangeSliderModel = selection("jupyter.widget.MultipleSelection"),

  IntRangeSliderModel = widget_spec(
    traits = c(value = range_value("trait_int", "c(0L, 1L)")),
    defaults = c(value = "c(0L, 1L)")
  ),
  FloatRangeSliderModel = widget_spec(
    traits = c(value = range_value("trait_float", "c(0, 1)")),
    defaults = c(value = "c(0, 1)")
  ),

  ImageModel = media(),
  AudioModel = media(),
  VideoModel = media(),

  # The names of ipywidgets' classes, where they aren't their models'
  DatetimeModel = widget_spec(name = "DatetimePicker"),
  TimeModel = widget_spec(name = "TimePicker"),
  NaiveDatetimeModel = widget_spec(
    name = "NaiveDatetimePicker",
    traits = c(
      value = naive_datetime,
      min = naive_datetime,
      max = naive_datetime
    )
  ),

  ControllerModel = widget_spec(
    traits = c(
      axes = 'trait_array(list(), items = trait_widget("jupyter.widget.ControllerAxis"), help = "The axes on the gamepad.", read_only = TRUE)',
      buttons = 'trait_array(list(), items = trait_widget("jupyter.widget.ControllerButton"), help = "The buttons on the gamepad.", read_only = TRUE)'
    )
  )
)

generate_widgets(specs = specs, file = "R/generated.R")
