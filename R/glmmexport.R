# ============================================================
# MODEL SUMMARY EXPORT
# ============================================================
#
# Exports model results to a single Excel Summary sheet.
#
# Includes:
#   - Fixed-effect coefficient estimates
#   - Confidence intervals
#   - Exponentiated estimates
#   - Exponentiated confidence intervals
#   - Standard errors
#   - Random-intercept variance
#   - p-values
#   - AIC
#   - BIC
#   - Log likelihood
#   - Optional car::vif() results from a separately fitted model
#
# IMPORTANT:
#
# The VIF model is NOT fitted by this function.
# You fit the VIF model yourself and pass it using:
#
#   vif_model = my_vif_model
#
#
# Example:
#
# mixed_model <- lme4::glmer(
#   outcome ~ age + sex + treatment + (1 | ID),
#   family = binomial,
#   data = dat
# )
#
# vif_model <- glm(
#   outcome ~ age + sex + treatment,
#   family = binomial,
#   data = dat
# )
#
# export_model_summary(
#   model = mixed_model,
#   vif_model = vif_model,
#   model_id = 1,
#   note = "Primary adjusted model",
#   file = "model_summaries.xlsx"
# )
#
#
# Required packages:
#
#   broom.mixed
#   car
#   dplyr
#   glue
#   openxlsx
#
# ============================================================



# ============================================================
# FUNCTION 1:
# EXTRACT CAR::VIF RESULTS
# ============================================================

extract_car_vif <- function(vif_model) {

  if (is.null(vif_model)) {
    return(NULL)
  }


  # Run car::vif() on the model supplied by the user

  vif_result <- car::vif(vif_model)


  # ----------------------------------------------------------
  # CASE 1:
  # car::vif() returns a matrix.
  #
  # This normally occurs when factors / multi-df predictors
  # are present.
  #
  # Typical columns:
  #
  #   GVIF
  #   Df
  #   GVIF^(1/(2*Df))
  #
  # ----------------------------------------------------------

  if (is.matrix(vif_result)) {

    gvif_values <- as.numeric(
      vif_result[, "GVIF"]
    )

    df_values <- as.numeric(
      vif_result[, "Df"]
    )


    # Calculate adjusted GVIF ourselves so this does not depend
    # on the exact name car gives the adjusted-GVIF column.

    adjusted_values <- gvif_values ^ (
      1 / (2 * df_values)
    )


    vif_output <- data.frame(

      term = rownames(vif_result),

      # Ordinary VIF is left blank for multi-df terms
      VIF = NA_real_,

      GVIF = gvif_values,

      GVIF_df = df_values,

      GVIF_adjusted = adjusted_values,

      stringsAsFactors = FALSE
    )



  } else {

    # --------------------------------------------------------
    # CASE 2:
    # car::vif() returns a named numeric vector.
    #
    # This is the standard VIF output where predictors have
    # one degree of freedom.
    # --------------------------------------------------------

    vif_output <- data.frame(

      term = names(vif_result),

      VIF = as.numeric(vif_result),

      GVIF = NA_real_,

      GVIF_df = NA_real_,

      GVIF_adjusted = NA_real_,

      stringsAsFactors = FALSE
    )
  }


  rownames(vif_output) <- NULL


  return(vif_output)
}



# ============================================================
# FUNCTION 2:
# EXPORT MODEL SUMMARY
# ============================================================

export_model_summary <- function(
    model,
    model_id = 1,
    note = NULL,
    vif_model = NULL,
    file = "model_summaries.xlsx"
) {


  # ==========================================================
  # SETTINGS
  # ==========================================================

  sheet <- "Summary"

  model_id_chr <- as.character(model_id)



  # ==========================================================
  # FIXED-EFFECT RESULTS
  # ==========================================================

  fixed <- broom.mixed::tidy(
    model,
    conf.int = TRUE,
    effects = "fixed"
  )


  # Add model ID and note

  fixed <- dplyr::mutate(
    fixed,
    model_id = model_id_chr,
    note = if (!is.null(note)) {
      as.character(note)
    } else {
      NA_character_
    }
  )



  # ----------------------------------------------------------
  # Some model classes do not return p-values.
  #
  # Add a blank p.value column in those circumstances rather
  # than allowing the export function to fail.
  # ----------------------------------------------------------

  if (!"p.value" %in% names(fixed)) {

    fixed$p.value <- NA_real_
  }



  # ==========================================================
  # MODEL FIT STATISTICS
  # ==========================================================

  fixed$AIC <- tryCatch(

    stats::AIC(model),

    error = function(e) {
      NA_real_
    }
  )


  fixed$BIC <- tryCatch(

    stats::BIC(model),

    error = function(e) {
      NA_real_
    }
  )


  fixed$Loglik <- tryCatch(

    as.numeric(
      stats::logLik(model)
    ),

    error = function(e) {
      NA_real_
    }
  )



  # ==========================================================
  # RANDOM-INTERCEPT VARIANCE
  # ==========================================================
  #
  # ran_pars with scales = "vcov" gives the variance/
  # covariance parameterisation rather than individual
  # random-effect values.
  #
  # If there is more than one random intercept, the first one
  # is currently retained in RE_variance.
  # ==========================================================

  re_var <- tryCatch(

    {

      random_parameters <- broom.mixed::tidy(
        model,
        effects = "ran_pars",
        scales = "vcov"
      )


      random_parameters <- dplyr::filter(
        random_parameters,
        grepl(
          "Intercept",
          term,
          fixed = TRUE
        )
      )


      random_parameters <- dplyr::select(
        random_parameters,
        term,
        estimate
      )


      random_parameters
    },

    error = function(e) {

      data.frame(
        term = character(),
        estimate = numeric()
      )
    }
  )



  fixed$RE_variance <- if (nrow(re_var) > 0) {

    re_var$estimate[1]

  } else {

    NA_real_
  }



  # ==========================================================
  # CREATE MAIN MODEL OUTPUT
  # ==========================================================
  #
  # Both coefficient scales are retained:
  #
  #   estimate
  #   conf.low
  #   conf.high
  #
  # and:
  #
  #   exp_estimate
  #   exp_conf.low
  #   exp_conf.high
  #
  # The exponentiated values are exp(beta) and exp(CI).
  #
  # ==========================================================

  output <- dplyr::transmute(

    fixed,

    model_id = model_id_chr,

    effect = effect,

    term = term,


    # --------------------------------------------------------
    # ORIGINAL / LOG COEFFICIENT SCALE
    # --------------------------------------------------------

    estimate = estimate,

    conf.low = conf.low,

    conf.high = conf.high,


    # --------------------------------------------------------
    # EXPONENTIATED SCALE
    # --------------------------------------------------------

    exp_estimate = exp(estimate),

    exp_conf.low = exp(conf.low),

    exp_conf.high = exp(conf.high),


    # --------------------------------------------------------
    # REMAINING MODEL RESULTS
    # --------------------------------------------------------

    std.error = std.error,

    RE_variance = RE_variance,

    p.value = p.value,

    AIC = AIC,

    BIC = BIC,


    # --------------------------------------------------------
    # VIF COLUMNS
    #
    # These remain empty for the main model rows.
    # They are populated by the companion VIF rows below.
    # --------------------------------------------------------

    VIF = NA_real_,

    GVIF = NA_real_,

    GVIF_df = NA_real_,

    GVIF_adjusted = NA_real_,


    Loglik = Loglik,

    note = note
  )



  # ==========================================================
  # OPTIONAL CAR::VIF RESULTS
  # ==========================================================
  #
  # If vif_model is supplied:
  #
  #   model 1
  #   model 1
  #   model 1
  #   1_VIF
  #   1_VIF
  #
  # will appear together in the spreadsheet.
  #
  # Nothing is fitted here.
  #
  # The function simply runs car::vif() on the model object
  # supplied using vif_model.
  # ==========================================================

  if (!is.null(vif_model)) {


    vif_values <- tryCatch(

      {

        extract_car_vif(
          vif_model
        )
      },

      error = function(e) {

        warning(
          glue::glue(
            "VIF extraction failed for model ",
            "{model_id_chr}: ",
            "{conditionMessage(e)}"
          )
        )

        NULL
      }
    )



    if (
      !is.null(vif_values) &&
      nrow(vif_values) > 0
    ) {


      # ------------------------------------------------------
      # Create note for the VIF rows
      # ------------------------------------------------------

      vif_note <- if (!is.null(note)) {

        paste0(
          note,
          " | car::vif()"
        )

      } else {

        "car::vif()"
      }



      # ------------------------------------------------------
      # Create VIF rows using the same column structure as the
      # main model table.
      # ------------------------------------------------------

      vif_output <- dplyr::transmute(

        vif_values,

        model_id = paste0(
          model_id_chr,
          "_VIF"
        ),

        effect = "VIF",

        term = term,


        # No coefficient estimates for diagnostic rows

        estimate = NA_real_,

        conf.low = NA_real_,

        conf.high = NA_real_,


        # No exponentiated estimates for diagnostic rows

        exp_estimate = NA_real_,

        exp_conf.low = NA_real_,

        exp_conf.high = NA_real_,


        std.error = NA_real_,

        RE_variance = NA_real_,

        p.value = NA_real_,

        AIC = NA_real_,

        BIC = NA_real_,


        # VIF results

        VIF = VIF,

        GVIF = GVIF,

        GVIF_df = GVIF_df,

        GVIF_adjusted = GVIF_adjusted,


        Loglik = NA_real_,

        note = vif_note
      )



      # ------------------------------------------------------
      # Place the VIF diagnostic immediately underneath the
      # associated model.
      # ------------------------------------------------------

      output <- dplyr::bind_rows(
        output,
        vif_output
      )
    }
  }



  # ==========================================================
  # CREATE OR LOAD WORKBOOK
  # ==========================================================

  if (file.exists(file)) {

    wb <- openxlsx::loadWorkbook(
      file
    )

  } else {

    wb <- openxlsx::createWorkbook()
  }



  # ==========================================================
  # HANDLE EXISTING SUMMARY SHEET
  # ==========================================================

  if (sheet %in% names(wb)) {


    existing <- tryCatch(

      {

        openxlsx::read.xlsx(
          wb,
          sheet = sheet
        )
      },

      error = function(e) {

        data.frame()
      }
    )



    # ========================================================
    # EXISTING RESULTS PRESENT
    # ========================================================

    if (nrow(existing) > 0) {


      # ------------------------------------------------------
      # Remove accidental header rows that may remain in older
      # workbooks produced by the previous block-writing
      # version of the function.
      #
      # For example:
      #
      # model_id | effect | term ...
      #
      # occurring halfway through the spreadsheet.
      # ------------------------------------------------------

      if ("model_id" %in% names(existing)) {

        existing <- existing[
          is.na(existing$model_id) |
            as.character(existing$model_id) != "model_id",
          ,
          drop = FALSE
        ]
      }



      # ------------------------------------------------------
      # Make older workbook versions compatible with the new
      # column structure.
      # ------------------------------------------------------

      required_columns <- names(output)


      missing_columns <- setdiff(
        required_columns,
        names(existing)
      )


      for (column_name in missing_columns) {

        existing[[column_name]] <- NA
      }



      # Only retain columns used by the current exporter.

      existing <- existing[
        ,
        required_columns,
        drop = FALSE
      ]



      # ======================================================
      # STANDARDISE COLUMN TYPES
      # ======================================================

      character_columns <- c(
        "model_id",
        "effect",
        "term",
        "note"
      )


      numeric_columns <- c(

        # Original coefficient scale

        "estimate",
        "conf.low",
        "conf.high",

        # Exponentiated scale

        "exp_estimate",
        "exp_conf.low",
        "exp_conf.high",

        # Remaining results

        "std.error",
        "RE_variance",
        "p.value",
        "AIC",
        "BIC",

        # VIF

        "VIF",
        "GVIF",
        "GVIF_df",
        "GVIF_adjusted",

        "Loglik"
      )



      for (column_name in character_columns) {

        existing[[column_name]] <- as.character(
          existing[[column_name]]
        )
      }



      for (column_name in numeric_columns) {

        existing[[column_name]] <- suppressWarnings(
          as.numeric(
            existing[[column_name]]
          )
        )
      }



      # ======================================================
      # REMOVE PREVIOUS VERSION OF THE CURRENT MODEL
      # ======================================================
      #
      # This is important for safe rerunning.
      #
      # If model_id = 12:
      #
      #   12
      #   12_VIF
      #
      # are removed before the updated results are added.
      #
      # This means rerunning model 12 replaces model 12 rather
      # than creating duplicates or overwriting model 11.
      # ======================================================

      ids_to_replace <- c(

        model_id_chr,

        paste0(
          model_id_chr,
          "_VIF"
        )
      )



      existing <- existing[
        !existing$model_id %in% ids_to_replace,
        ,
        drop = FALSE
      ]



      # ------------------------------------------------------
      # Append the current model and its VIF results.
      # ------------------------------------------------------

      combined <- dplyr::bind_rows(
        existing,
        output
      )



    } else {

      combined <- output
    }



    # ========================================================
    # REBUILD SUMMARY SHEET
    # ========================================================
    #
    # This deliberately avoids calculating a startRow.
    #
    # The previous implementation used:
    #
    #   nrow(existing_data) + 10
    #
    # which could point to an already occupied Excel row
    # because read.xlsx() ignores empty rows by default.
    #
    # Instead, the complete Summary table is rewritten safely.
    #
    # Other workbook sheets are not touched.
    # ========================================================

    openxlsx::removeWorksheet(
      wb,
      sheet
    )


    openxlsx::addWorksheet(
      wb,
      sheet
    )



  } else {


    # ========================================================
    # NO SUMMARY SHEET EXISTS YET
    # ========================================================

    openxlsx::addWorksheet(
      wb,
      sheet
    )


    combined <- output
  }



  # ==========================================================
  # WRITE COMPLETE SUMMARY TABLE
  # ==========================================================

  openxlsx::writeData(
    wb,
    sheet,
    combined,
    startRow = 1,
    colNames = TRUE
  )



  # ==========================================================
  # EXCEL FORMATTING
  # ==========================================================


  # Freeze column headings

  openxlsx::freezePane(
    wb,
    sheet,
    firstRow = TRUE
  )



  # Automatically size columns

  openxlsx::setColWidths(
    wb,
    sheet,
    cols = seq_len(
      ncol(combined)
    ),
    widths = "auto"
  )



  # ==========================================================
  # SAVE WORKBOOK
  # ==========================================================

  openxlsx::saveWorkbook(
    wb,
    file,
    overwrite = TRUE
  )



  # ==========================================================
  # CONSOLE MESSAGE
  # ==========================================================

  if (!is.null(vif_model)) {

    message(
      glue::glue(
        "Model {model_id_chr} and VIF results exported to {file}"
      )
    )

  } else {

    message(
      glue::glue(
        "Model {model_id_chr} exported to {file}"
      )
    )
  }



  # Return the exported rows invisibly.
  #
  # This means:
  #
  # x <- export_model_summary(...)
  #
  # can be used for debugging without printing the entire
  # table during normal use.

  invisible(output)
}
