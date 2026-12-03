ref <- jsonlite::fromJSON(test_path("ubc_calculator_cases.json"))
cases <- ref$cases

run_case <- function(i) {
  fullpiers(ga_weeks = cases$ga_weeks[i], ga_days = cases$ga_days[i],
            chest_pain_dyspnoea = cases$chest_pain[i], spo2 = cases$spo2[i],
            platelets = cases$platelets[i], creatinine = cases$creatinine[i],
            ast = cases$ast[i],
            creatinine_unit = if (cases$creatinine_unit[i] == "mg/dL") "mg/dL" else "umol/L")
}

test_that("probabilities match the UBC fullPIERS calculator to 1 decimal (45 cases)", {
  expect_equal(nrow(cases), 45)
  for (i in seq_len(nrow(cases))) {
    r <- run_case(i)
    expect_identical(sprintf("%.1f", r$probability_percent), cases$calculator_percent[i],
                     label = paste("case", i, cases$why[i]))
  }
})

test_that("calculator coefficients round to the published equation", {
  expect_equal(signif(fullpierspexa:::.fp_coef, 3), fullpierspexa:::.fp_coef_published)
})

test_that("the published 3-figure coefficients give nearly the same results", {
  b <- fullpierspexa:::.fp_coef_published
  d <- vapply(seq_len(nrow(cases)), function(i) {
    r <- run_case(i)
    ga <- r$gestational_age_weeks; cr <- r$creatinine_umol_l; s <- r$spo2_used
    plt <- cases$platelets[i]; ast <- cases$ast[i]; cp <- as.numeric(cases$chest_pain[i] == "yes")
    lp <- b[["intercept"]] + b[["ga"]] * ga + b[["chest_pain"]] * cp + b[["creatinine"]] * cr +
      b[["platelets"]] * plt + b[["platelets2"]] * plt^2 + b[["ast"]] * ast + b[["ast2"]] * ast^2 +
      b[["creatinine_platelets"]] * cr * plt + b[["platelets_ast"]] * plt * ast +
      b[["platelets_spo2"]] * plt * s
    abs(100 / (1 + exp(-lp)) - r$probability_percent)
  }, numeric(1))
  typical <- cases$why %in% c("typical", "high risk", "low risk", "very high risk")
  expect_lt(max(d[typical]), 1)
})

test_that("gestational age days are weeks + days/7", {
  a <- fullpiers(33, 3, "no", 97, 150, 60, 25)
  b <- fullpiers(33 + 3 / 7, 0, "no", 97, 150, 60, 25)
  expect_equal(a$gestational_age_weeks, 33 + 3 / 7)
  expect_equal(a$probability, b$probability)
})

test_that("unknown SpO2 uses 97% and says so; a missing value is an error", {
  a <- fullpiers(34, 0, "no", "unknown", 200, 70, 30)
  b <- fullpiers(34, 0, "no", 97, 200, 70, 30)
  expect_true(a$spo2_imputed)
  expect_false(b$spo2_imputed)
  expect_equal(a$probability, b$probability)
  expect_true(any(grepl("97%", a$notes)))
  expect_error(fullpiers(34, 0, "no", NULL, 200, 70, 30), "unknown")
  expect_error(model_run(model_input = list(ga_weeks = 34, ga_days = 0, chest_pain_dyspnoea = "no",
                                            platelets = 200, creatinine = 70, ast = 30)), "spo2")
})

test_that("ALT is used only when AST is not given", {
  a <- fullpiers(34, 0, "no", 97, 200, 70, alt = 30)
  b <- fullpiers(34, 0, "no", 97, 200, 70, ast = 30)
  c <- fullpiers(34, 0, "no", 97, 200, 70, ast = 30, alt = 300)
  expect_equal(a$probability, b$probability)
  expect_equal(c$probability, b$probability)
  expect_identical(a$liver_enzyme, "ALT (no AST given)")
  expect_identical(c$liver_enzyme, "AST")
})

test_that("creatinine in mg/dL is converted as in the calculator", {
  a <- fullpiers(34, 0, "no", 97, 200, 0.8, 30, creatinine_unit = "mg/dL")
  expect_equal(a$creatinine_umol_l, 0.8 * 10000 / 113.118)
})

test_that("inputs outside the calculator's limits are rejected", {
  ok <- list(ga_weeks = 33, ga_days = 0, chest_pain_dyspnoea = "no", spo2 = 97,
             platelets = 150, creatinine = 60, ast = 25)
  bad <- function(...) do.call(fullpiers, utils::modifyList(ok, list(...)))
  expect_error(bad(ga_weeks = 19), "ga_weeks")
  expect_error(bad(ga_weeks = 44), "ga_weeks")
  expect_error(bad(ga_days = 7), "ga_days")
  expect_error(bad(spo2 = 69), "spo2")
  expect_error(bad(spo2 = 100.5), "spo2")
  expect_error(bad(platelets = 0.5), "platelets")
  expect_error(bad(platelets = 701), "platelets")
  expect_error(bad(creatinine = 0.5), "creatinine")
  expect_error(bad(creatinine = 301), "creatinine")
  expect_error(bad(creatinine = 3.6, creatinine_unit = "mg/dL"), "creatinine")
  expect_error(bad(ast = -1), "ast")
  expect_error(bad(ast = 2001), "ast")
  expect_error(bad(chest_pain_dyspnoea = "maybe"), "chest_pain")
  expect_error(bad(creatinine_unit = "mmol/L"), "creatinine_unit")
})

test_that("model_run accepts wrapped, unwrapped and aliased input", {
  a <- model_run(model_input = get_default_input())
  b <- do.call(model_run, get_default_input())
  c <- model_run(model_input = list(gestational_age_weeks = 34, gestational_age_days = 0,
                                    chest_pain = FALSE, oxygen_saturation = 97,
                                    platelet_count = 200, serum_creatinine = 70,
                                    aspartate_transaminase = 30))
  expect_identical(a, b)
  expect_identical(a, c)
  expect_identical(sprintf("%.1f", a$probability_percent), "1.2")
  s <- lapply(get_sample_input(), function(x) model_run(model_input = x))
  expect_length(s, 3)
})

test_that("gateway returns JSON with full precision", {
  j <- gateway(model_input = get_default_input())
  x <- jsonlite::fromJSON(j)
  expect_equal(x$probability, model_run(model_input = get_default_input())$probability, tolerance = 1e-14)
})
