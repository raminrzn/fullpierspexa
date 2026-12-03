# fullpierspexa

The original **fullPIERS** model: the probability of a combined adverse
maternal outcome within 48 hours of admission with pre-eclampsia.

von Dadelszen P, Payne B, Li J, et al. Prediction of adverse maternal outcomes
in pre-eclampsia: development and validation of the fullPIERS model.
*Lancet.* 2011;377(9761):219–227.
[doi:10.1016/S0140-6736(10)61351-7](https://doi.org/10.1016/S0140-6736(10)61351-7)

The model was developed in 2,023 women admitted with pre-eclampsia to
tertiary units in Canada, the UK, Australia and New Zealand (1,935 with
complete data). Pre-eclampsia includes HELLP syndrome, superimposed
pre-eclampsia and pre-eclampsia first arising after delivery. The outcome
combines maternal death and serious central nervous system,
cardiorespiratory, hepatic, renal and haematological morbidity. This package
does not cover miniPIERS, PREP-S, or recalibrated or extended versions such as
the PlGF model.

## Equation

logit(p) = 2.68 − 5.41×10⁻² GA + 1.23 chest pain or dyspnoea − 2.71×10⁻²
creatinine + 2.07×10⁻¹ platelets + 4.00×10⁻⁵ platelets² + 1.01×10⁻² AST −
3.05×10⁻⁶ AST² + 2.50×10⁻⁴ creatinine × platelets − 6.99×10⁻⁵ platelets ×
AST − 2.56×10⁻³ platelets × SpO2

| Input | Unit | Range accepted |
|---|---|---|
| ga_weeks, ga_days | gestational age, weeks + days (GA = weeks + days/7); at delivery if pre-eclampsia arose after delivery | 20–43 weeks, 0–6 days |
| chest_pain_dyspnoea | yes/no | |
| spo2 | pulse oximetry, %, or `"unknown"` | 70–100 |
| platelets | 10⁹/L | 1–700 |
| creatinine | µmol/L, or mg/dL with `creatinine_unit = "mg/dL"` | 1–300 µmol/L; 0–3.5 mg/dL |
| ast | aspartate transaminase, U/L; give `alt` instead if AST was not measured | 0–2000 |

**Sources.**

- **Equation:** pages 223–224 of the *Lancet* paper. Box 1 of the
  temporal and external validation paper gives the same equation (Ukah et
  al., *Pregnancy Hypertens* 2019;15:42–50,
  [doi:10.1016/j.preghy.2018.01.004](https://doi.org/10.1016/j.preghy.2018.01.004)).
- **Coefficients:** the package uses the full-precision coefficients from
  the authors' calculator (UBC PRE-EMPT,
  [pre-empt.obgyn.ubc.ca](https://pre-empt.obgyn.ubc.ca/home-page/past-projects/fullpiers/),
  script dated 24 June 2022). Each rounds to the published value. Using the
  rounded published values instead changes results by a median of 0.09 and a
  maximum of 2.9 percentage points over the validation cases below.
- **Gestational-age days, the mg/dL conversion (× 10000/113.118) and the
  input limits:** as in the calculator.
- **Unknown SpO2:** set to 97%. This is how missing values were handled in
  model development (*Lancet*, pages 221–222) and what the calculator says to
  enter. It is applied only when you give `spo2 = "unknown"`, and the result
  says so. Leaving `spo2` out is an error.
- **AST or ALT:** the paper uses AST. The calculator asks for "AST/ALT", and
  the validation study used ALT when AST was missing. Here `alt` is used only
  when `ast` is not given, and the result says so.

In development, each value was the worst in the first 48 hours (e.g. the
lowest platelet count). Because of the squared and interaction terms, the
model gives implausible results at extremes: for example, an AST of 2000 U/L
gives 0.0%, in this package and in the calculator.

## Validation

The UBC calculator was run on 45 cases on 3 December 2026
(`tests/testthat/ubc_calculator_cases.json`). This package gives the same
probability to the calculator's 1 decimal in all 45:

- typical cases;
- every input at the bottom and top of its range;
- decimal inputs and creatinine in mg/dL;
- 24 random cases.

The calculator also rejected the same 12 out-of-range inputs that this
package rejects.

## Use

```r
fullpiers(ga_weeks = 34, ga_days = 0, chest_pain_dyspnoea = "no", spo2 = 97,
          platelets = 200, creatinine = 70, ast = 30)
# probability_percent 1.24
```

On ModelsCloud: `{"model_input": {"ga_weeks": 34, "ga_days": 0, "chest_pain_dyspnoea": "no", "spo2": 97, "platelets": 200, "creatinine": 70, "ast": 30}}`.

This package implements the published equation; it contains no code from the
calculator. For research use.

## Licence

GPL-3.
