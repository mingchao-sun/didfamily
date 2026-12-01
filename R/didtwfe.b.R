
didtwfeClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "didtwfeClass",
    inherit = didtwfeBase,
    private = list(
        .init = function() dc_single_init(self, "twfe"),
        .run = function() dc_single_run(self, "twfe"),
        .plot = function(image, ggtheme, theme, ...) dc_single_plot(image, ggtheme, self$options)
    )
)
