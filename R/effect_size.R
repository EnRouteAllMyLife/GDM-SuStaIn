#effect_size = function(data, i, by_y, labels){
#  data = data |>filter(!is.na(get(i)))
#  if (is.numeric(data|>pull(i))){
#    ez = effectsize::cohens_d(get(i) ~ get(by_y), data = data)$Cohens_d
#  }
#  else{
#    ez = effectsize::cramers_v(table(data|>pull(i), data|>pull(by_y)))$Cramers_v
#  }
#  return(data.frame(Variable = labels, ez = sprintf("%.2f",ez)))
#}

effect_size = function(data, i, by_y, labels) {
  df = data |>
    filter(!is.na(.data[[i]]), !is.na(.data[[by_y]]))
  
  # return NA if no usable rows
  if (nrow(df) == 0) {
    return(data.frame(Variable = labels, ez = NA_character_))
  }
  
  # grouping variable must have at least 2 levels
  if (length(unique(df[[by_y]])) < 2) {
    return(data.frame(Variable = labels, ez = NA_character_))
  }
  
  if (is.numeric(df[[i]])) {
    # numeric variable also needs variation
    if (length(unique(df[[i]])) < 2) {
      ez = NA
    } else {
      ez = tryCatch(
        effectsize::cohens_d(df[[i]] ~ df[[by_y]])$Cohens_d,
        error = function(e) NA
      )
    }
  } else {
    tab = table(df[[i]], df[[by_y]])
    
    # need at least 2 rows and 2 columns in contingency table
    if (nrow(tab) < 2 || ncol(tab) < 2) {
      ez = NA
    } else {
      ez = tryCatch(
        effectsize::cramers_v(tab)$Cramers_v,
        error = function(e) NA
      )
    }
  }
  
  data.frame(
    Variable = labels,
    ez = ifelse(is.na(ez), NA_character_, sprintf("%.2f", ez))
  )
}
