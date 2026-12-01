
didbjsClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "didbjsClass",
    inherit = didbjsBase,
    private = list(
        .init = function() dc_single_init(self, "bjs"),
        .run = function() dc_single_run(self, "bjs"),
        .plot = function(image, ggtheme, theme, ...) dc_single_plot(image, ggtheme, self$options)
    )
)
