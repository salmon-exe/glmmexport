# Hello, world!
#
# This is an example function named 'hello'
# which prints 'Hello, world!'.
#
# You can learn more about package authoring with RStudio at:
#
#   https://r-pkgs.org
#
# Some useful keyboard shortcuts for package authoring:
#
#   Install Package:           'Cmd + Shift + B'
#   Check Package:             'Cmd + Shift + E'
#   Test Package:              'Cmd + Shift + T'
#
# library(glmmTMB)
#
# # useful functions for this model
#
# # create a model list
#
# model_list <- list(
#   model1 = glmmTMB(...),
#   model2 = glmmTMB(...),
# #   model3 = glmmTMB(...)
# # )
#
# # loop models together for export
#
# for (i in seq_along(model_list)) {
#   export_model_summary(
#     model = model_list[[i]],
#     model_id = i,
#     note = paste("Model", i),
#     file = "model_summaries.xlsx"
#   )
# }
#
#
# # or this can be used sequentially to add to the workbook
#
# export_model_summary(m1, model_id = 1, note = "BASELINE MODEL")
#
# # change numbering on each model for the list
