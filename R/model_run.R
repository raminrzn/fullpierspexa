.fp_vars <- c("ga_weeks", "ga_days", "chest_pain_dyspnoea", "spo2", "platelets",
              "creatinine", "creatinine_unit", "ast", "alt")
.fp_alias <- c(gestational_age_weeks = "ga_weeks", weeks = "ga_weeks",
               gestational_age_days = "ga_days", days = "ga_days",
               chest_pain_dyspnea = "chest_pain_dyspnoea", chest_pain = "chest_pain_dyspnoea",
               chest_pain_or_dyspnoea = "chest_pain_dyspnoea",
               chest_pain_or_dyspnea = "chest_pain_dyspnoea",
               spo2_percent = "spo2", oxygen_saturation = "spo2",
               platelet_count = "platelets", plt = "platelets",
               serum_creatinine = "creatinine", creat = "creatinine",
               creatinine_units = "creatinine_unit",
               aspartate_transaminase = "ast", alanine_transaminase = "alt")

#' fullPIERS (ModelsCloud entry point)
#' @param ... The input fields as named arguments, or one unnamed list.
#' @param model_input Named list of inputs; see [fullpiers()].
#' @return See [fullpiers()].
#' @export
model_run <- function(..., model_input = NULL) {
  dots <- list(...)
  if (is.null(model_input) && length(dots) == 1L && is.null(names(dots)) && is.list(dots[[1]])) {
    model_input <- dots[[1]]
    dots <- list()
  }
  args <- .fp_normalize(model_input, dots, .fp_vars, .fp_alias)
  if (is.null(args)) stop("No input supplied.", call. = FALSE)
  need <- c("ga_weeks", "ga_days", "chest_pain_dyspnoea", "spo2", "platelets", "creatinine")
  missing <- setdiff(need, names(args))
  if (length(missing))
    stop("Missing input(s): ", paste(missing, collapse = ", "),
         ". Give ga_weeks and ga_days, chest_pain_dyspnoea (yes/no), spo2 (% or \"unknown\"), platelets (10^9/L), creatinine (umol/L) and ast (U/L).",
         call. = FALSE)
  do.call(fullpiers, args)
}

#' Example inputs
#' @param n Optional number of rows.
#' @param ... Ignored.
#' @export
get_sample_input <- function(n = NULL, ...) {
  rows <- list(get_default_input(),
               list(ga_weeks = 30, ga_days = 3, chest_pain_dyspnoea = "yes", spo2 = 94,
                    platelets = 90, creatinine = 110, ast = 250),
               list(ga_weeks = 36, ga_days = 6, chest_pain_dyspnoea = "no", spo2 = "unknown",
                    platelets = 250, creatinine = 0.6, creatinine_unit = "mg/dL", ast = 20))
  if (!is.null(n)) rows <- utils::head(rows, n)
  rows
}

#' Default input
#' @param ... Ignored.
#' @export
get_default_input <- function(...) {
  list(ga_weeks = 34, ga_days = 0, chest_pain_dyspnoea = "no", spo2 = 97,
       platelets = 200, creatinine = 70, ast = 30)
}
