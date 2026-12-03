# fullPIERS (von Dadelszen P, Payne B, Li J, et al. Lancet. 2011;377:219-227.
# doi:10.1016/S0140-6736(10)61351-7).
#
# logit(p) = 2.68 - 5.41e-2 GA + 1.23 chest pain/dyspnoea - 2.71e-2 creatinine
#   + 2.07e-1 platelets + 4.00e-5 platelets^2 + 1.01e-2 AST - 3.05e-6 AST^2
#   + 2.50e-4 creatinine x platelets - 6.99e-5 platelets x AST
#   - 2.56e-3 platelets x SpO2
# Published equation: Lancet 2011, pages 223-224 (Results), and Box 1 of Ukah
# UV, et al. Pregnancy Hypertens. 2019;15:42-50 (doi:10.1016/j.preghy.2018.01.004).
# The coefficients below carry the extra digits of the authors' calculator
# (UBC PRE-EMPT, pre-empt.obgyn.ubc.ca, script last modified 2022-06-24); each
# rounds to the published value. Gestational age is weeks + days/7, as in the
# calculator; creatinine in mg/dL is converted with x 10000 / 113.118, as in the
# calculator. Missing SpO2 = 97%: Lancet 2011, pages 221-222.

.fp_coef <- c(intercept = 2.681699, ga = -5.412243e-2, chest_pain = 1.229604,
              creatinine = -2.712048e-2, platelets = 2.065665e-1,
              platelets2 = 3.997709e-5, ast = 1.009217e-2, ast2 = -3.050728e-6,
              creatinine_platelets = 2.497414e-4, platelets_ast = -6.994139e-5,
              platelets_spo2 = -2.557062e-3)

# As printed in the Lancet paper and in Box 1 of Ukah et al.
.fp_coef_published <- c(intercept = 2.68, ga = -5.41e-2, chest_pain = 1.23,
                        creatinine = -2.71e-2, platelets = 2.07e-1,
                        platelets2 = 4.00e-5, ast = 1.01e-2, ast2 = -3.05e-6,
                        creatinine_platelets = 2.50e-4, platelets_ast = -6.99e-5,
                        platelets_spo2 = -2.56e-3)

.fp_num <- function(x, name, lo, hi, unit = "") {
  if (is.null(x) || length(x) != 1L) stop("`", name, "` is required (one value).", call. = FALSE)
  v <- suppressWarnings(as.numeric(x))
  if (is.na(v) || !is.finite(v)) stop("`", name, "` must be a number.", call. = FALSE)
  if (v < lo || v > hi) stop("`", name, "` must be from ", lo, " to ", hi, unit, ".", call. = FALSE)
  v
}

.fp_yesno <- function(x, name) {
  if (is.null(x) || length(x) != 1L) stop("`", name, "` is required: yes or no.", call. = FALSE)
  if (is.logical(x) && !is.na(x)) return(as.numeric(x))
  if (is.numeric(x) && x %in% c(0, 1)) return(as.numeric(x))
  v <- tolower(trimws(as.character(x)))
  if (v %in% c("yes", "y", "true", "1")) return(1)
  if (v %in% c("no", "n", "false", "0")) return(0)
  stop("`", name, "` must be yes or no.", call. = FALSE)
}

#' fullPIERS: risk of adverse maternal outcomes in pre-eclampsia
#'
#' The original fullPIERS model (von Dadelszen et al., Lancet 2011): the
#' probability of a combined adverse maternal outcome (death or serious
#' central nervous system, cardiorespiratory, hepatic, renal or haematological
#' morbidity) within 48 hours of admission with pre-eclampsia, for women in
#' hospital in high-income settings. Not miniPIERS, PREP-S, or recalibrated or
#' extended (e.g. PlGF) versions.
#'
#' Coefficients are those of the authors' online calculator, which round to
#' the published equation.
#'
#' @param ga_weeks Gestational age, completed weeks (20-43). For pre-eclampsia
#'   first arising after delivery, the gestational age at delivery.
#' @param ga_days Extra days (0-6). Gestational age = weeks + days/7.
#' @param chest_pain_dyspnoea Chest pain or dyspnoea: yes/no.
#' @param spo2 Oxygen saturation by pulse oximetry, % (70-100), or
#'   `"unknown"`. Unknown SpO2 is set to 97%, as in model development and
#'   the calculator; the result then says so.
#' @param platelets Platelet count, 10^9/L (1-700).
#' @param creatinine Serum creatinine (1-300 umol/L, or 0-3.5 mg/dL).
#' @param ast Aspartate transaminase, U/L (0-2000).
#' @param alt Alanine transaminase, U/L (0-2000), used only when `ast` is not
#'   given. The calculator asks for "AST/ALT".
#' @param creatinine_unit `"umol/L"` (default) or `"mg/dL"`.
#' @return A list with `probability` (0-1), `probability_percent`,
#'   `linear_predictor`, the values used (`gestational_age_weeks`,
#'   `creatinine_umol_l`, `spo2_used`, `spo2_imputed`, `liver_enzyme`) and
#'   `notes`.
#' @references von Dadelszen P, Payne B, Li J, et al. *Lancet.*
#'   2011;377(9761):219-227. \doi{10.1016/S0140-6736(10)61351-7}
#' @examples
#' fullpiers(ga_weeks = 34, ga_days = 0, chest_pain_dyspnoea = "no", spo2 = 97,
#'           platelets = 200, creatinine = 70, ast = 30)
#' @export
fullpiers <- function(ga_weeks, ga_days, chest_pain_dyspnoea, spo2, platelets,
                      creatinine, ast = NULL, alt = NULL, creatinine_unit = "umol/L") {
  w <- .fp_num(ga_weeks, "ga_weeks", 20, 43, " weeks")
  d <- .fp_num(ga_days, "ga_days", 0, 6, " days")
  ga <- w + d / 7
  cp <- .fp_yesno(chest_pain_dyspnoea, "chest_pain_dyspnoea")

  if (is.null(spo2) || length(spo2) != 1L)
    stop("`spo2` is required: a value from 70 to 100 (%), or \"unknown\" to use 97%.", call. = FALSE)
  imputed <- is.character(spo2) && tolower(trimws(spo2)) %in% c("unknown", "not measured", "missing", "na")
  s <- if (imputed) 97 else .fp_num(spo2, "spo2", 70, 100, "%")

  plt <- .fp_num(platelets, "platelets", 1, 700, " x10^9/L")

  unit <- tolower(gsub("[^a-z/]", "", tolower(as.character(creatinine_unit))))
  if (unit %in% c("umol/l", "mol/l", "micromol/l", "um")) {
    cr <- .fp_num(creatinine, "creatinine", 1, 300, " umol/L")
  } else if (unit %in% c("mg/dl", "mgdl")) {
    cr <- .fp_num(creatinine, "creatinine", 0, 3.5, " mg/dL") * 10000 / 113.118
  } else {
    stop("`creatinine_unit` must be \"umol/L\" or \"mg/dL\".", call. = FALSE)
  }

  if (!is.null(ast)) {
    enz <- .fp_num(ast, "ast", 0, 2000, " U/L")
    enz_name <- "AST"
  } else if (!is.null(alt)) {
    enz <- .fp_num(alt, "alt", 0, 2000, " U/L")
    enz_name <- "ALT (no AST given)"
  } else {
    stop("`ast` (U/L) is required; give `alt` if AST was not measured.", call. = FALSE)
  }

  b <- .fp_coef
  lp <- b[["intercept"]] + b[["ga"]] * ga + b[["chest_pain"]] * cp +
    b[["creatinine"]] * cr + b[["platelets"]] * plt + b[["platelets2"]] * plt^2 +
    b[["ast"]] * enz + b[["ast2"]] * enz^2 + b[["creatinine_platelets"]] * cr * plt +
    b[["platelets_ast"]] * plt * enz + b[["platelets_spo2"]] * plt * s
  p <- 1 / (1 + exp(-lp))

  notes <- c("Probability of a combined adverse maternal outcome within 48 hours of admission with pre-eclampsia (fullPIERS, 2011). In development, each value was the worst in the first 48 hours.",
             "The squared and interaction terms can give implausible results at extreme values (e.g. very high AST or platelet counts).")
  if (imputed) notes <- c(notes, "SpO2 was not measured and was set to 97%, as in model development.")
  if (enz_name != "AST") notes <- c(notes, "ALT was used in place of AST.")

  list(probability = p,
       probability_percent = 100 * p,
       linear_predictor = lp,
       gestational_age_weeks = ga,
       creatinine_umol_l = cr,
       spo2_used = s,
       spo2_imputed = imputed,
       liver_enzyme = enz_name,
       notes = notes)
}
