# ============================================================
# GLMM MODEL SUMMARY EXPORT
# ============================================================
#
# Exports:
#   - Fixed-effect coefficients
#   - Confidence intervals
#   - Exponentiated coefficients and CIs
#   - Standard errors
#   - Random-intercept variance
#   - p-values
#   - AIC / BIC / log likelihood
#   - Optional car::vif() values from a separately fitted model
#
# VIF behaviour:
#
#   1. If the VIF term exactly matches a coefficient term,
#      the VIF is inserted directly into that model row.
#
#   2. If the VIF term cannot be matched exactly, it is
#      appended below the model as a separate *_VIF row.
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

  vif_result <- car::vif(vif_model)


  # ----------------------------------------------------------
  # car::vif() may return a matrix when factors or other
  # multi-degree-of-freedom terms are present.
  #
  # In that case use:
  #
  #   GVIF^(1/(2*Df))
  #
  # as the single VIF-like measure.
  # ----------------------------------------------------------

  if (is.matrix(vif_result)) {

    gvif <- as.numeric(
      vif_result[, "GVIF"]
    )

    df <- as.numeric(
      vif_result[, "Df"]
    )

    vif_value <- gvif^(1 / (2 * df))

    vif_output <- data.frame(
      term = rownames(vif_result),
      VIF = vif_value,
      stringsAsFactors = FALSE
    )

  } else {

    # Standard one-df VIF output

    vif_output <- data.frame(
      term = names(vif_result),
      VIF = as.numeric(vif_result),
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

  sheet <- "Summary"

  model_id_chr <- as.character(model_id)



  # ==========================================================
  # FIXED EFFECTS
  # ==========================================================

  fixed <- broom.mixed::tidy(
    model,
    conf.int = TRUE,
    effects = "fixed"
  )


  fixed <- dplyr::mutate(
    fixed,
    model_id = model_id_chr,
    note = if (!is.null(note)) {
      as.character(note)
    } else {
      NA_character_
    }
  )


  # Some model classes do not return p-values

  if (!"p.value" %in% names(fixed)) {
    fixed$p.value <- NA_real_
  }



  # ==========================================================
  # MODEL FIT STATISTICS
  # ==========================================================

  fixed$AIC <- tryCatch(
    stats::AIC(model),
    error = function(e) NA_real_
  )


  fixed$BIC <- tryCatch(
    stats::BIC(model),
    error = function(e) NA_real_
  )


  fixed$Loglik <- tryCatch(
    as.numeric(
      stats::logLik(model)
    ),
    error = function(e) NA_real_
  )



  # ==========================================================
  # RANDOM-INTERCEPT VARIANCE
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

  output <- dplyr::transmute(

    fixed,

    model_id = model_id_chr,

    effect = effect,

    term = term,


    # Original coefficient scale

    estimate = estimate,

    conf.low = conf.low,

    conf.high = conf.high,


    # Exponentiated scale

    exp_estimate = exp(estimate),

    exp_conf.low = exp(conf.low),

    exp_conf.high = exp(conf.high),


    # Other statistics

    std.error = std.error,

    RE_variance = RE_variance,

    p.value = p.value,

    AIC = AIC,

    BIC = BIC,


    # Single VIF column

    VIF = NA_real_,


    Loglik = Loglik,

    note = note
  )



  # ==========================================================
  # OPTIONAL CAR::VIF RESULTS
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


      # ======================================================
      # INSERT MATCHING VIF VALUES INTO MAIN MODEL ROWS
      # ======================================================
      #
      # Exact term-name matching only.
      #
      # Example:
      #
      # model term: study_month
      # VIF term:   study_month
      #
      # -> VIF inserted directly into model row.
      #
      # ======================================================

      output <- output %>%

        dplyr::left_join(
          vif_values,
          by = "term",
          suffix = c("", ".car")
        ) %>%

        dplyr::mutate(

          VIF = dplyr::coalesce(
            VIF.car,
            VIF
          )
        ) %>%

        dplyr::select(
          -VIF.car
        )



      # ======================================================
      # IDENTIFY VIF TERMS THAT COULD NOT BE MATCHED
      # ======================================================

      unmatched_vif <- vif_values %>%

        dplyr::filter(
          !term %in% output$term
        )



      # ======================================================
      # APPEND ONLY UNMATCHED VIF TERMS
      # ======================================================

      if (nrow(unmatched_vif) > 0) {


        vif_note <- if (!is.null(note)) {

          paste0(
            note,
            " | unmatched car::vif() term"
          )

        } else {

          "Unmatched car::vif() term"
        }



        vif_output <- unmatched_vif %>%

          dplyr::transmute(

            model_id = paste0(
              model_id_chr,
              "_VIF"
            ),

            effect = "VIF",

            term = term,


            estimate = NA_real_,

            conf.low = NA_real_,

            conf.high = NA_real_,


            exp_estimate = NA_real_,

            exp_conf.low = NA_real_,

            exp_conf.high = NA_real_,


            std.error = NA_real_,

            RE_variance = NA_real_,

            p.value = NA_real_,

            AIC = NA_real_,

            BIC = NA_real_,


            VIF = VIF,


            Loglik = NA_real_,

            note = vif_note
          )


        output <- dplyr::bind_rows(
          output,
          vif_output
        )
      }
    }
  }



  # ==========================================================
  # DISPLAY WHAT IS BEING EXPORTED
  # ==========================================================
  #
  # Useful protection against accidentally exporting the
  # wrong model object.
  # ==========================================================

  model_formula <- tryCatch(

    paste(
      deparse(
        stats::formula(model)
      ),
      collapse = " "
    ),

    error = function(e) {
      NA_character_
    }
  )


  number_fixed <- sum(
    output$effect == "fixed",
    na.rm = TRUE
  )


  message(
    glue::glue(
      "Exporting {model_id_chr}: ",
      "{number_fixed} fixed-effect coefficient(s) | ",
      "Formula: {model_formula}"
    )
  )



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

        suppressWarnings(

          openxlsx::read.xlsx(
            wb,
            sheet = sheet
          )
        )
      },

      error = function(e) {

        NULL
      }
    )



    # ========================================================
    # EMPTY WORKSHEET
    # ========================================================

    if (
      is.null(existing) ||
      NROW(existing) == 0
    ) {

      combined <- output


    } else {


      # ------------------------------------------------------
      # Remove old repeated header rows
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
      # Make older workbooks compatible with current columns
      # ------------------------------------------------------

      required_columns <- names(output)


      missing_columns <- setdiff(
        required_columns,
        names(existing)
      )


      for (column_name in missing_columns) {
        existing[[column_name]] <- NA
      }



      # ------------------------------------------------------
      # Remove obsolete columns from older versions
      # ------------------------------------------------------
      #
      # For example:
      #
      # GVIF
      # GVIF_df
      # GVIF_adjusted
      #
      # ------------------------------------------------------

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

        "estimate",

        "conf.low",

        "conf.high",

        "exp_estimate",

        "exp_conf.low",

        "exp_conf.high",

        "std.error",

        "RE_variance",

        "p.value",

        "AIC",

        "BIC",

        "VIF",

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
      # REMOVE OLD VERSION OF CURRENT MODEL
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



      # ======================================================
      # APPEND CURRENT MODEL
      # ======================================================

      combined <- dplyr::bind_rows(
        existing,
        output
      )
    }



    # ========================================================
    # REBUILD SUMMARY SHEET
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
    # NEW SUMMARY SHEET
    # ========================================================

    openxlsx::addWorksheet(
      wb,
      sheet
    )


    combined <- output
  }



  # ==========================================================
  # WRITE COMPLETE TABLE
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

  openxlsx::freezePane(
    wb,
    sheet,
    firstRow = TRUE
  )


  openxlsx::setColWidths(
    wb,
    sheet,
    cols = seq_len(
      ncol(combined)
    ),
    widths = "auto"
  )



  # ==========================================================
  # SAVE
  # ==========================================================

  openxlsx::saveWorkbook(
    wb,
    file,
    overwrite = TRUE
  )



  # ==========================================================
  # COMPLETION MESSAGE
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


  invisible(output)
}


## running package github info

install.packages(c("usethis", "gitcreds"))
usethis::use_mit_license("Your Name")   # lets other people use it
packageVersion("glmmexport")            # note this for the paper

usethis::use_git_config(user.name = "salmon-exe", user.email = "s.woodnutt@gmail.com")
usethis::create_github_token()   # opens GitHub: click Generate, copy the token
gitcreds::gitcreds_set()         # paste the token here

usethis::use_git()                     # say yes to commit; restart RStudio if asked
usethis::use_github(private = TRUE)    # creates the repository and uploads
