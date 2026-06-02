glm_mixed_gdm = function(data, covariates, time,
                         predictor, outcome, id) {
  
  formula_str = paste0(
    outcome, " ~ ",
    paste(covariates, collapse = " + "), " + ",
    paste0(predictor, " * ", time),
    " + (1|", id, ")"
  )
  
  glm_model = lme4::glmer(
    formula = as.formula(formula_str),
    data = data,
    family = binomial(link = "logit")
  )
  
  ci = confint(glm_model, parm = "beta_", method = "Wald") |>
    as.data.frame() |>
    tibble::rownames_to_column("terms")
  
  glm_sum = summary(glm_model)
  
  glm_coeff = glm_sum$coefficients |>
    as.data.frame() |>
    tibble::rownames_to_column("terms") |>
    dplyr::inner_join(ci, by = "terms") |>
    dplyr::filter(
      !stringr::str_detect(terms, paste(covariates, collapse = "|")),
      terms != "(Intercept)"
    ) |>
    dplyr::mutate(
      id_cnt = dplyr::n_distinct(data[[id]]),
      observation = nrow(data)
    ) |>
    dplyr::rename(
      p = `Pr(>|z|)`,
      lower_ci = `2.5 %`,
      upper_ci = `97.5 %`
    ) |>
    dplyr::mutate(
      OR = exp(Estimate),
      OR_lower = exp(lower_ci),
      OR_upper = exp(upper_ci),
      Estimate = sprintf("%.2f", Estimate),
      ci = sprintf("(%.2f, %.2f)", lower_ci, upper_ci),
      OR = sprintf("%.3f", OR),
      OR_ci = sprintf("(%.3f, %.3f)", OR_lower, OR_upper)
    ) |>
    dplyr::select(terms, Estimate, ci, OR, OR_ci, p)
  
  return(glm_coeff)
}
