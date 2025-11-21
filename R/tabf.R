#' Chisq test
#'
#' @param dat1
#' @param stratas
#' @param catVars
#'
#' @return
#' @export
#'
#' @examples
tab.Chisq = function(dat1, stratas, catVars){
  var_label(dat1) <- NULL
  dat1 = remove_labels(dat1)
  dat1 %>%
    select(stratas, all_of(catVars)) %>%
    pivot_longer(-c(stratas), names_to = "variables", values_to ="values")%>%
    group_by(variables, values) %>%
    count(!!sym(stratas)) %>%
    pivot_wider(names_from = stratas, values_from =n) %>%
    ungroup() %>%
    select(-values) %>%
    nest(dat = -variables) %>%
    mutate(
      fit = map(dat,
                ~chisq.test(.x)),
      tidied = map(fit, tidy)
    ) %>%
    unnest(tidied) %>%
    select(variables, p.value) %>%
    mutate(p.value = ifelse(p.value <0.001, "<0.001", sprintf("%.3f", p.value)))
}

#' T-test
#'
#' @param dat1
#' @param stratas
#' @param conVars
#'
#' @return
#' @export
#'
#' @examples
tab.Ttest =function(dat1, stratas, conVars){
  var_label(dat1) <- NULL
  dat1 = remove_labels(dat1)
  dat1 %>%
    mutate(stratas = !!sym(stratas)) %>%
    select(stratas, conVars) %>%
    pivot_longer(-c(stratas), names_to = "variables", values_to ="values") %>%
    nest(dat = -variables) %>%
    mutate(
      fit   =map(dat, ~t.test(.$values ~ .$stratas)),
      tidied=map(fit, tidy)
    ) %>%
    unnest(tidied) %>%
    select(variables, p.value) %>%
    mutate(p.value = ifelse(p.value <0.001, "<0.001", sprintf("%.3f", p.value)))
}

#' table 1 functon for public health (col sum)
#'
#' @param dat1
#' @param stratas
#' @param catVars
#' @param conVars
#'
#' @return
#' @export
#'
#' @examples
tabf = function(dat1, stratas, catVars, conVars){
  var_label(dat1) <- NULL
  dat1 = remove_labels(dat1)

  if(!missing(catVars)) {
    varOrdercat = tibble("variables"=c(catVars)) %>%
      mutate(order = row_number())
  } else {varOrdercat = tibble("variables"=NULL, "order"=NULL)}
  if (!missing(conVars)) {
    varOrdercon = tibble("variables"=c(conVars)) %>%
      mutate(order = row_number())
  } else {varOrdercon = tibble("variables"=NULL, "order"=NULL)}

  varOrder = rbind(varOrdercat, varOrdercon) %>% na.omit()



  if(!missing(catVars)){
    catTab = dat1 %>%
      select(stratas, all_of(catVars)) %>%
      mutate(across(everything(), as.character)) %>%
      pivot_longer(-c(stratas), names_to = "variables", values_to ="values")%>%
      group_by( variables, values) %>%
      count(!!sym(stratas)) %>%
      mutate(prob = n/sum(n),
             smry= sprintf("%.0f (%.1f%%)", n, prob*100)
      ) %>%
      select(-n, -prob) %>%
      ungroup() %>%
      pivot_wider(names_from = stratas, values_from =smry)
  } else {
    catTab = dat1 %>%
      select(stratas) %>%
      mutate(nothing =1) %>%
      pivot_longer(-c(stratas), names_to = "variables", values_to ="values")%>%
      group_by( variables, values) %>%
      count(!!sym(stratas)) %>%
      mutate(prob = n/sum(n),
             smry= sprintf("%.0f (%.1f%%)", n, prob*100)
      ) %>%
      select(-n, -prob) %>%
      ungroup() %>%
      pivot_wider(names_from = stratas, values_from =smry) %>%
      filter(variables !="nothing")
  }

  if(!missing(conVars)){
    conTab =
      dat1 %>%
      select(stratas, all_of(conVars)) %>%
      pivot_longer(-c(stratas), names_to = "variables", values_to ="values")%>%
      group_by( !!sym(stratas), variables) %>%
      summarise(avg = mean(values, na.rm =TRUE),
                std = sd(values, na.rm =TRUE)
      ) %>%
      mutate(smry  = sprintf("%.1f\u00b1%.1f", avg, std)) %>%
      select(stratas, variables, smry)%>%
      ungroup() %>%
      pivot_wider(names_from = stratas, values_from =smry) %>%
      mutate(values ="")
  } else {
    conTab =
      dat1 %>%
      select(stratas) %>%
      mutate(nothing =1) %>%
      pivot_longer(-c(stratas), names_to = "variables", values_to ="values")%>%
      group_by( !!sym(stratas), variables) %>%
      summarise(avg = mean(values, na.rm =TRUE),
                std = sd(values, na.rm =TRUE)
      ) %>%
      mutate(smry  = sprintf("%.1f\u00b1%.1f", avg, std)) %>%
      select(stratas, variables, smry)%>%
      ungroup() %>%
      pivot_wider(names_from = stratas, values_from =smry) %>%
      mutate(values ="") %>%
      filter(variables !="nothing")

  }

  tabDat = rbind(catTab, conTab)
  if(!missing(catVars)){
    catPvalue =
      dat1 %>%
      select(stratas, catVars) %>%
      mutate(across(everything(), as.character)) %>%
      pivot_longer(-c(stratas), names_to = "variables", values_to ="values")%>%
      group_by(variables, values) %>%
      count(!!sym(stratas)) %>%
      pivot_wider(names_from = stratas, values_from =n) %>%
      ungroup() %>%
      select(-values) %>%
      nest(dat = -variables) %>%
      mutate(
        fit = map(dat,
                  ~chisq.test(.x)),
        tidied = map(fit, tidy)
      ) %>%
      unnest(tidied) %>%
      select(variables, p.value) %>%
      mutate(p.value = ifelse(p.value <0.001, "<0.001", sprintf("%.3f", p.value)))
  } else {
    catPvalue = data.frame(variables=c(""), p.value=c(""))
  }
  if(!missing(conVars)){
    conPvalue=dat1 %>%
      mutate(stratas = !!sym(stratas)) %>%
      select(stratas, all_of(conVars)) %>%
      pivot_longer(-c(stratas), names_to = "variables", values_to ="values") %>%
      nest(dat = -variables) %>%
      mutate(
        fit   =map(dat, ~t.test(.$values ~ .$stratas)),
        tidied=map(fit, tidy)
      ) %>%
      unnest(tidied) %>%
      select(variables, p.value) %>%
      mutate(p.value = ifelse(p.value <0.001, "<0.001", sprintf("%.3f", p.value)))
  } else {
    conPvalue = data.frame(variables=c(""), p.value=c(""))
  }
  tabPvalue = rbind(catPvalue, conPvalue) %>% na.omit()

  tab1 = tabDat %>%
    left_join(tabPvalue, by=c("variables")) %>%
    left_join(varOrder, by = c("variables")) %>%
    arrange(order, values) %>%
    group_by(variables) %>%
    mutate(ranks = row_number()) %>%
    mutate(p.value   = ifelse(ranks==min(ranks), p.value,   "")) %>%
    mutate(variables = ifelse(ranks==min(ranks), variables, "")) %>%
    ungroup() %>%
    select(-order, -ranks)%>%
    mutate(values = str_replace(values, "[:digit:]\\.", ""))
  return(tab1)
}  %>% suppressWarnings()





#' Table 1 for public health (row sum)
#'
#' @param dat1
#' @param stratas
#' @param catVars
#' @param conVars
#'
#' @return
#' @export
#'
#' @examples
tabf2 = function(dat1, stratas, catVars, conVars){
  var_label(dat1) <- NULL
  dat1 = remove_labels(dat1)
  if(!missing(catVars)) {
    varOrdercat = tibble("variables"=c(catVars)) %>%
      mutate(order = row_number())
  } else {varOrdercat = tibble("variables"=NULL, "order"=NULL)}
  if (!missing(conVars)) {
    varOrdercon = tibble("variables"=c(conVars)) %>%
      mutate(order = row_number())
  } else {varOrdercon = tibble("variables"=NULL, "order"=NULL)}

  varOrder = rbind(varOrdercat, varOrdercon) %>% na.omit()

  if(!missing(catVars)){
    catTab = dat1 %>%
      select(stratas, all_of(catVars)) %>%
      mutate(across(everything(), as.character)) %>%
      pivot_longer(-c(stratas), names_to = "variables", values_to ="values")%>%
      group_by(!!sym(stratas), variables) %>%
      count(values) %>%
      mutate(prob = n/sum(n),
             smry= sprintf("%.0f (%.1f%%)", n, prob*100)
      ) %>%
      select(-n, -prob) %>%
      ungroup() %>%
      pivot_wider(names_from = stratas, values_from =smry)
  } else {
    catTab = dat1 %>%
      select(stratas) %>%
      mutate(nothing =1) %>%
      pivot_longer(-c(stratas), names_to = "variables", values_to ="values")%>%
      group_by(!!sym(stratas), variables) %>%
      count(values) %>%
      mutate(prob = n/sum(n),
             smry= sprintf("%.0f (%.1f%%)", n, prob*100)
      ) %>%
      select(-n, -prob) %>%
      ungroup() %>%
      pivot_wider(names_from = stratas, values_from =smry) %>%
      filter(variables !="nothing")
  }


  if(!missing(conVars)){
    conTab =
      dat1 %>%
      select(stratas, all_of(conVars)) %>%
      pivot_longer(-c(stratas), names_to = "variables", values_to ="values")%>%
      group_by( !!sym(stratas), variables) %>%
      summarise(avg = mean(values, na.rm =TRUE),
                std = sd(values, na.rm =TRUE)
      ) %>%
      mutate(smry  = sprintf("%.1f\u00b1%.1f", avg, std)) %>%
      select(stratas, variables, smry)%>%
      ungroup() %>%
      pivot_wider(names_from = stratas, values_from =smry) %>%
      mutate(values ="")
  } else {
    conTab =
      dat1 %>%
      select(stratas) %>%
      mutate(nothing =1) %>%
      pivot_longer(-c(stratas), names_to = "variables", values_to ="values")%>%
      group_by( !!sym(stratas), variables) %>%
      summarise(avg = mean(values, na.rm =TRUE),
                std = sd(values, na.rm =TRUE)
      ) %>%
      mutate(smry  = sprintf("%.1f\u00b1%.1f", avg, std)) %>%
      select(stratas, variables, smry)%>%
      ungroup() %>%
      pivot_wider(names_from = stratas, values_from =smry) %>%
      mutate(values ="") %>%
      filter(variables !="nothing")

  }

  tabDat = rbind(catTab, conTab)

  if(!missing(catVars)){
    catPvalue =
      dat1 %>%
      select(stratas, catVars) %>%
      mutate(across(everything(), as.character)) %>%
      pivot_longer(-c(stratas), names_to = "variables", values_to ="values")%>%
      group_by(variables, values) %>%
      count(!!sym(stratas)) %>%
      pivot_wider(names_from = stratas, values_from =n) %>%
      ungroup() %>%
      select(-values) %>%
      nest(dat = -variables) %>%
      mutate(
        fit = map(dat,
                  ~chisq.test(.x)),
        tidied = map(fit, tidy)
      ) %>%
      unnest(tidied) %>%
      select(variables, p.value) %>%
      mutate(p.value = ifelse(p.value <0.001, "<0.001", sprintf("%.3f", p.value)))
  } else {
    catPvalue = data.frame(variables=c(""), p.value=c(""))
  }

  if(!missing(conVars)){
    conPvalue=dat1 %>%
      mutate(stratas = !!sym(stratas)) %>%
      select(stratas, all_of(conVars)) %>%
      pivot_longer(-c(stratas), names_to = "variables", values_to ="values") %>%
      nest(dat = -variables) %>%
      mutate(
        fit   =map(dat, ~t.test(.$values ~ .$stratas)),
        tidied=map(fit, tidy)
      ) %>%
      unnest(tidied) %>%
      select(variables, p.value) %>%
      mutate(p.value = ifelse(p.value <0.001, "<0.001", sprintf("%.3f", p.value)))
  } else {
    conPvalue = data.frame(variables=c(""), p.value=c(""))
  }


  tabPvalue = rbind(catPvalue, conPvalue)

  tab1 = tabDat %>%
    left_join(tabPvalue, by=c("variables")) %>%
    left_join(varOrder, by = c("variables")) %>%
    arrange(order, values) %>%
    group_by(variables) %>%
    mutate(ranks = row_number()) %>%
    mutate(p.value   = ifelse(ranks==min(ranks), p.value,   "")) %>%
    mutate(variables = ifelse(ranks==min(ranks), variables, "")) %>%
    ungroup() %>%
    select(-order, -ranks)%>%
    mutate(values = str_replace(values, "[:digit:]\\.", ""))
  return(tab1)
}  %>% suppressWarnings()

#' logistic regression model summary
#'
#' @param mod
#'
#' @return
#' @export
#'
#' @examples
modsmryf=function(mod) {
  cbind(mod$coefficients %>% exp(.), confint.default(mod)%>% exp(.), mod %>% tidy() %>% select(p.value))}

#' logistic regression model summary
#'
#' @param a
#'
#' @return
#' @export
#'
#' @examples
oddf=function(a){
  if(!missing(a)){
    mm = modsmryf(a)
    mm1 = mm%>%
      data.frame() %>%
      setNames(c("or", "ll", "ul", "pvalue")) %>%
      mutate(keys=rownames(mm))
    if(!any(is.na(a$xlevels))){
      if(length(a$xlevels) ==0){
        tts =  a$model %>% colnames() %>% .[-1]
        t1 = list()
        for (i in 1:c(length(tts))){
          t1[[tts[i]]] = c("")
        }

      } else{
        t1 = a$xlevels
      }

      bm1 = map(1:length(t1),function(x){tibble(variables= names(t1)[x], values = t1[[x]])}) %>% do.call(rbind, .)
    } else {
      t1 = data.frame();bm1=data.frame()
    }
    numeric_cols = a$model %>% select(where(is.numeric))
    if(ncol(numeric_cols) > 0){
      bm2 = numeric_cols %>% slice(1:2) %>% pivot_longer(everything()) %>% select(variables = name) %>% mutate(values="") %>% unique()
    } else {
      bm2 = data.frame()
    }
    bm0 = rbind(bm1, bm2) %>% mutate(keys= paste0(variables, values)) %>%
      unique()

    atab= bm0 %>%
      left_join(mm1, by=c("keys")) %>%
      mutate(OR95CI = case_when(
        is.na(or) ~ "<i>1.00 (reference)</i>",
        pvalue < 0.05 ~ sprintf("<b>%.2f (%.2f-%.2f)</b>", round(or, 2), round(ll, 2), round(ul, 2)),
        TRUE ~ sprintf("%.2f (%.2f-%.2f)", round(or, 2), round(ll, 2), round(ul, 2))
      )) %>%
      #mutate(values = case_when(
      #  pvalue <0.05 ~ sprintf("<b>%s</b>", values),
      #  TRUE ~ values
      #)) %>%
      select(variables, values, OR95CI)
    return(atab)
  } else {
    atab = data.frame("variables"=c(NA), "values"=c(NA), "OR95CI"=c(NA))
    return(atab)
  }
} %>% suppressWarnings()


#' Two or more logistic regression model summary table
#'
#' @param ...
#'
#' @return
#' @export
#'
#' @examples
oddsf = function(..., model_names = NULL){
  arglist = list(...)
  tt = map(arglist, oddf) %>%
    reduce(full_join, by=c("variables", "values"))
  vl = c(length(tt)-2)

  if (is.null(model_names)) {
    model_names = paste0("Model.", as.roman(1:vl))
  }

  # Ensure that the number of models matches the number of columns
  model_names = head(c(model_names, rep("", vl - length(model_names))), vl)

  ys =  arglist[[1]]$formula[2] %>% as.character() %>% str_replace(., "\\=\\=", "of") %>%
    str_replace_all(., '\\"', "")

  tt = tt %>% setNames(c("Variables", "Values", model_names))

  return(tt)
}


#' Two or more logistic regression model summary table with html
#'
#' @param ...
#'
#' @return
#' @export
#'
#' @examples
oddsTabf = function(..., model_names = NULL){
  arglist = list(...)
  mod1 = arglist[[1]]
  tt = map(arglist, oddf) %>%
    reduce(full_join, by=c("variables", "values"))
  vl = c(length(tt)-2)
  if (is.null(model_names)) {
    model_names = paste0("Model.", as.roman(1:vl))
  }
  ys =  mod1$formula[2] %>% as.character() %>% str_replace(., "\\=\\=", "of") %>%
    str_replace_all(., '\\"', "")
  tt = tt %>% setNames(c("Variables", "Values", model_names))
  tt %>%  `rownames<-`(NULL) %>%
    group_by(Variables) %>%
    mutate(rank = row_number()) %>%
    mutate(Variables = ifelse(rank == min(rank), Variables, "")) %>%
    mutate_at(., vars(starts_with("Model")), ~replace(., is.na(.), "")) %>%
    ungroup() %>% select(-rank) %>%
    addHtmlTableStyle(align = 'll') %>%
    htmlTable(
      rnames = FALSE,
      caption = sprintf("Table. OR(95%%CI) for %s", ys)

    )

}






#' Two or more logistic regression model data.frame
#'
#' @param a
#'
#' @return
#' @export
#'
#' @examples
oddf0=function(a){
  if(!missing(a)){
    mm = modsmryf(a)
    mm1 = mm%>%
      data.frame() %>%
      setNames(c("or", "ll", "ul", "pvalue")) %>%
      mutate(keys=rownames(mm))
    if(!any(is.na(a$xlevels))){
      t1 = a$xlevels
      bm1 = map(1:length(t1),function(x){tibble(variables= names(t1)[x], values = t1[[x]])}) %>% do.call(rbind, .)
    } else {
      t1 = data.frame();bm1=data.frame()
    }
    numeric_cols = a$model %>% select(where(is.numeric))
    if(ncol(numeric_cols) > 0){
      bm2 = numeric_cols %>% slice(1:2) %>% pivot_longer(everything()) %>% select(variables = name) %>% mutate(values="") %>% unique()
    } else {
      bm2 = data.frame()
    }
    bm0 = rbind(bm1, bm2) %>% mutate(keys= paste0(variables, values))

    atab= bm0 %>%
      left_join(mm1, by=c("keys")) %>%
      mutate(or = ifelse(is.na(or), 1.00, or),
             ll = ifelse(is.na(ll), 1.00, ll),
             ul = ifelse(is.na(ul), 1.00, ul)
      ) %>%
      select(variables, values, or, ll, ul)

    return(atab)
  } else {
    atab = data.frame("variables"=c(NA), "values"=c(NA), "OR95CI"=c(NA))
    return(atab)
  }
} %>% suppressWarnings()


# ============================================================================
# WEIGHTED ANALYSIS FUNCTIONS
# ============================================================================

#' Weighted Table 1 for survey data
#'
#' @param dat1 Data frame
#' @param stratas Stratification variable name
#' @param catVars Character vector of categorical variable names
#' @param conVars Character vector of continuous variable names
#' @param weight Weight variable name (default: "wt1")
#'
#' @return Data frame with weighted descriptive statistics
#' @export
#'
#' @examples
#' \dontrun{
#' tabf_w(kwcs_2023_7th, stratas="gender", catVars=c("age_group"),
#'        conVars=c("work_hours"), weight="wt1")
#' }
tabf_w = function(dat1, stratas, catVars, conVars, weight = "wt1"){

  if(!weight %in% names(dat1)){
    stop(paste0("Weight variable '", weight, "' not found in data"))
  }

  var_label(dat1) <- NULL
  dat1 = remove_labels(dat1)

  # Create survey design object
  design <- survey::svydesign(ids = ~1, weights = as.formula(paste0("~", weight)), data = dat1)

  if(!missing(catVars)) {
    varOrdercat = tibble("variables"=c(catVars)) %>%
      mutate(order = row_number())
  } else {varOrdercat = tibble("variables"=NULL, "order"=NULL)}

  if (!missing(conVars)) {
    varOrdercon = tibble("variables"=c(conVars)) %>%
      mutate(order = row_number())
  } else {varOrdercon = tibble("variables"=NULL, "order"=NULL)}

  varOrder = rbind(varOrdercat, varOrdercon) %>% na.omit()

  # Weighted categorical statistics
  if(!missing(catVars)){
    catTab = map_dfr(catVars, function(var){
      formula_str = as.formula(paste0("~", var, "+", stratas))
      svytab = survey::svytable(formula_str, design)

      prop_tab = prop.table(svytab, margin = 2)

      result = as.data.frame(svytab) %>%
        setNames(c("values", stratas, "n")) %>%
        left_join(
          as.data.frame(prop_tab) %>%
            setNames(c("values", stratas, "prob")),
          by = c("values", stratas)
        ) %>%
        mutate(smry = sprintf("%.0f (%.1f%%)", n, prob*100),
               variables = var) %>%
        select(variables, values, !!sym(stratas), smry) %>%
        pivot_wider(names_from = !!sym(stratas), values_from = smry)
    })
  } else {
    catTab = data.frame()
  }

  # Weighted continuous statistics
  if(!missing(conVars)){
    conTab = map_dfr(conVars, function(var){
      strata_levels = unique(dat1[[stratas]])

      result = map_dfr(strata_levels, function(level){
        sub_design = subset(design, get(stratas) == level)

        mean_val = survey::svymean(as.formula(paste0("~", var)), sub_design, na.rm = TRUE)[1]
        var_val = survey::svyvar(as.formula(paste0("~", var)), sub_design, na.rm = TRUE)[1]
        std_val = sqrt(var_val)

        tibble(
          variables = var,
          strata_val = level,
          smry = sprintf("%.1f±%.1f", mean_val, std_val)
        )
      })

      result %>%
        pivot_wider(names_from = strata_val, values_from = smry) %>%
        mutate(values = "")
    })
  } else {
    conTab = data.frame()
  }

  tabDat = rbind(catTab, conTab)

  # Weighted p-values
  if(!missing(catVars)){
    catPvalue = map_dfr(catVars, function(var){
      formula_str = as.formula(paste0("~", var, "+", stratas))
      test = survey::svychisq(formula_str, design)
      tibble(
        variables = var,
        p.value = ifelse(test$p.value < 0.001, "<0.001", sprintf("%.3f", test$p.value))
      )
    })
  } else {
    catPvalue = data.frame(variables=c(""), p.value=c(""))
  }

  if(!missing(conVars)){
    conPvalue = map_dfr(conVars, function(var){
      formula_str = as.formula(paste0(var, "~", stratas))
      test = survey::svyglm(formula_str, design)
      aov_test = anova(test, test.statistic = "F")
      tibble(
        variables = var,
        p.value = ifelse(aov_test$p[2] < 0.001, "<0.001", sprintf("%.3f", aov_test$p[2]))
      )
    })
  } else {
    conPvalue = data.frame(variables=c(""), p.value=c(""))
  }

  tabPvalue = rbind(catPvalue, conPvalue) %>% na.omit()

  tab1 = tabDat %>%
    left_join(tabPvalue, by=c("variables")) %>%
    left_join(varOrder, by = c("variables")) %>%
    arrange(order, values) %>%
    group_by(variables) %>%
    mutate(ranks = row_number()) %>%
    mutate(p.value   = ifelse(ranks==min(ranks), p.value,   "")) %>%
    mutate(variables = ifelse(ranks==min(ranks), variables, "")) %>%
    ungroup() %>%
    select(-order, -ranks) %>%
    mutate(values = str_replace(values, "[:digit:]\\.", ""))

  return(tab1)
} %>% suppressWarnings()


# ============================================================================
# RECODING HELPER FUNCTIONS
# ============================================================================

#' Recode missing values (8, 9) to NA
#'
#' @param data Data frame
#' @param vars Character vector of variable names to recode. If NULL, applies to all numeric variables
#' @param codes Numeric vector of codes to treat as missing (default: c(8, 9, 77, 88, 99))
#'
#' @return Data frame with recoded missing values
#' @export
#'
#' @examples
#' \dontrun{
#' data_clean <- recode_missing(kwcs_2023_7th, codes = c(8, 9))
#' }
recode_missing = function(data, vars = NULL, codes = c(8, 9, 77, 88, 99)){
  if(is.null(vars)){
    vars = names(data)[sapply(data, is.numeric)]
  }

  for(var in vars){
    if(var %in% names(data)){
      data[[var]][data[[var]] %in% codes] = NA
    }
  }

  return(data)
}

#' Recode age into age groups
#'
#' @param data Data frame
#' @param age_var Name of age variable (default: "age")
#' @param breaks Age breaks (default: c(0, 30, 40, 50, 60, 100))
#' @param labels Age group labels (default: auto-generated)
#' @param new_var Name of new variable (default: "age_group")
#'
#' @return Data frame with new age_group variable
#' @export
#'
#' @examples
#' \dontrun{
#' data <- recode_age_group(kwcs_2023_7th)
#' }
recode_age_group = function(data, age_var = "age",
                            breaks = c(0, 30, 40, 50, 60, 100),
                            labels = NULL,
                            new_var = "age_group"){

  if(!age_var %in% names(data)){
    stop(paste0("Age variable '", age_var, "' not found in data"))
  }

  if(is.null(labels)){
    labels = paste0(breaks[-length(breaks)], "-", breaks[-1]-1)
    labels[length(labels)] = paste0(breaks[length(breaks)-1], "+")
  }

  data[[new_var]] = cut(data[[age_var]],
                        breaks = breaks,
                        labels = labels,
                        right = FALSE)

  return(data)
}

#' Recode binary variables (1/2) to (0/1)
#'
#' @param data Data frame
#' @param vars Character vector of variable names
#' @param reverse Logical, if TRUE recodes 1->1, 2->0; if FALSE recodes 1->0, 2->1 (default: FALSE)
#'
#' @return Data frame with recoded variables
#' @export
#'
#' @examples
#' \dontrun{
#' data <- recode_binary(kwcs_2023_7th, vars = c("gender"))
#' }
recode_binary = function(data, vars, reverse = FALSE){
  for(var in vars){
    if(var %in% names(data)){
      if(reverse){
        data[[var]] = ifelse(data[[var]] == 1, 1,
                            ifelse(data[[var]] == 2, 0, NA))
      } else {
        data[[var]] = ifelse(data[[var]] == 1, 0,
                            ifelse(data[[var]] == 2, 1, NA))
      }
    }
  }
  return(data)
}

#' Apply common recoding patterns to KWCS data
#'
#' @param data Data frame (KWCS data)
#' @param recode_age Logical, recode age groups (default: TRUE)
#' @param recode_na Logical, recode missing values (default: TRUE)
#' @param age_breaks Age breaks for age groups
#'
#' @return Data frame with common recodings applied
#' @export
#'
#' @examples
#' \dontrun{
#' data(kwcs_2023_7th)
#' data_clean <- recode_common(kwcs_2023_7th)
#' }
recode_common = function(data, recode_age = TRUE, recode_na = TRUE,
                        age_breaks = c(0, 30, 40, 50, 60, 100)){

  result = data

  # Recode missing values
  if(recode_na){
    message("Recoding missing values (8, 9, 77, 88, 99) to NA...")
    result = recode_missing(result)
  }

  # Recode age groups
  if(recode_age && "age" %in% names(result)){
    message("Creating age_group variable...")
    result = recode_age_group(result, breaks = age_breaks)
  }

  # Add gender labels if exists
  if("gender" %in% names(result)){
    message("Adding gender labels...")
    result$gender_label = factor(result$gender,
                                 levels = c(1, 2),
                                 labels = c("Male", "Female"))
  }

  message("Common recoding completed!")
  return(result)
}


# ============================================================================
# VARIABLE LOOKUP FUNCTIONS
# ============================================================================

#' Find variables by keyword search
#'
#' @param keyword Search keyword (supports Korean)
#' @param data Data frame (default: loads metadata from package)
#' @param search_in Where to search: "all", "name", "description", "question" (default: "all")
#'
#' @return Data frame with matching variables
#' @export
#'
#' @examples
#' \dontrun{
#' find_var("우울")  # Find depression-related variables
#' find_var("violence")
#' }
find_var = function(keyword, data = NULL, search_in = "all"){

  # Load metadata
  json_path = system.file("data", "questionnaire_full_validated_static.json", package = "epiaf")

  if(json_path == ""){
    json_path = "data/questionnaire_full_validated_static.json"
  }

  if(!file.exists(json_path)){
    stop("Metadata file not found. Make sure questionnaire JSON is in data/ folder.")
  }

  meta = jsonlite::fromJSON(json_path)

  # Extract all variables
  all_vars = list()
  for(cat in meta){
    for(var_name in names(cat$variables)){
      var_info = cat$variables[[var_name]]
      all_vars[[var_name]] = data.frame(
        variable = var_name,
        description = ifelse(is.null(var_info$variable_desc), "",
                           paste(var_info$variable_desc, collapse = " ")),
        question = ifelse(is.null(var_info$question_text), "", var_info$question_text),
        category = cat$category_name,
        stringsAsFactors = FALSE
      )
    }
  }

  var_df = do.call(rbind, all_vars)
  rownames(var_df) = NULL

  # Search
  if(search_in == "all"){
    matches = grepl(keyword, var_df$variable, ignore.case = TRUE) |
      grepl(keyword, var_df$description, ignore.case = TRUE) |
      grepl(keyword, var_df$question, ignore.case = TRUE)
  } else if(search_in == "name"){
    matches = grepl(keyword, var_df$variable, ignore.case = TRUE)
  } else if(search_in == "description"){
    matches = grepl(keyword, var_df$description, ignore.case = TRUE)
  } else if(search_in == "question"){
    matches = grepl(keyword, var_df$question, ignore.case = TRUE)
  }

  result = var_df[matches, ]

  if(nrow(result) == 0){
    message(paste0("No variables found matching '", keyword, "'"))
  } else {
    message(paste0("Found ", nrow(result), " variable(s) matching '", keyword, "'"))
  }

  return(result)
}

#' Get detailed information about a variable
#'
#' @param var_name Variable name
#' @param show_stats Logical, show statistics (default: TRUE)
#'
#' @return List with variable information
#' @export
#'
#' @examples
#' \dontrun{
#' var_info("gender")
#' var_info("asb1")  # Violence variable
#' }
var_info = function(var_name, show_stats = TRUE){

  # Load metadata
  json_path = system.file("data", "questionnaire_full_validated_static.json", package = "epiaf")

  if(json_path == ""){
    json_path = "data/questionnaire_full_validated_static.json"
  }

  if(!file.exists(json_path)){
    stop("Metadata file not found.")
  }

  meta = jsonlite::fromJSON(json_path)

  # Find variable
  found = FALSE
  for(cat in meta){
    if(var_name %in% names(cat$variables)){
      var_info_obj = cat$variables[[var_name]]
      found = TRUE
      break
    }
  }

  if(!found){
    stop(paste0("Variable '", var_name, "' not found in metadata"))
  }

  # Display information
  cat("=", rep("=", 70), "=\n", sep="")
  cat("Variable:", var_name, "\n")
  cat("=", rep("=", 70), "=\n", sep="")
  cat("\nDescription:", var_info_obj$variable_desc, "\n")
  cat("\nQuestion:", var_info_obj$question_text, "\n")

  if(show_stats && !is.null(var_info_obj$statistics)){
    cat("\n", rep("-", 72), "\n", sep="")
    cat("Statistics:\n")
    cat("  Total count:", var_info_obj$statistics$total_count, "\n")
    cat("  Valid count:", var_info_obj$statistics$valid_count, "\n")
    cat("  Missing count:", var_info_obj$statistics$missing_count, "\n")

    if(!is.null(var_info_obj$statistics$value_distribution)){
      cat("\nValue Distribution:\n")
      for(val in names(var_info_obj$statistics$value_distribution)){
        dist = var_info_obj$statistics$value_distribution[[val]]
        cat(sprintf("  %s: %d (%.1f%%)\n", val, dist$count, dist$percent))
      }
    }
  }

  if(!is.null(var_info_obj$analysis_guide)){
    cat("\n", rep("-", 72), "\n", sep="")
    cat("Analysis Guide:\n")
    cat("\nRecommended Analysis:\n", var_info_obj$analysis_guide$recommended_analysis, "\n")
    cat("\nRecoding Suggestion:\n", var_info_obj$analysis_guide$recoding_suggestion, "\n")
    cat("\nTypical Use Case:\n", var_info_obj$analysis_guide$typical_use_case, "\n")
    cat("\nCaveat:\n", var_info_obj$analysis_guide$caveat, "\n")
  }

  cat("=", rep("=", 70), "=\n", sep="")

  invisible(var_info_obj)
}


# ============================================================================
# EXPORT FUNCTIONS
# ============================================================================

#' Export table to Excel
#'
#' @param table Data frame or table object
#' @param filename Output filename (.xlsx)
#' @param sheet_name Sheet name (default: "Table1")
#' @param auto_width Logical, auto-adjust column width (default: TRUE)
#'
#' @return Invisibly returns the filename
#' @export
#'
#' @examples
#' \dontrun{
#' tab1 <- tabf(data, stratas="gender", catVars=c("age_group"))
#' export_table(tab1, "results/table1.xlsx")
#' }
export_table = function(table, filename, sheet_name = "Table1", auto_width = TRUE){

  if(!requireNamespace("openxlsx", quietly = TRUE)){
    stop("Package 'openxlsx' is required. Install it with: install.packages('openxlsx')")
  }

  # Create workbook
  wb = openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, sheet_name)
  openxlsx::writeData(wb, sheet_name, table)

  # Style header
  header_style = openxlsx::createStyle(
    fontSize = 11,
    fontColour = "#FFFFFF",
    halign = "center",
    fgFill = "#4F81BD",
    border = "TopBottomLeftRight",
    borderColour = "#000000",
    textDecoration = "bold"
  )

  openxlsx::addStyle(wb, sheet_name, header_style, rows = 1, cols = 1:ncol(table), gridExpand = TRUE)

  # Auto-adjust column width
  if(auto_width){
    openxlsx::setColWidths(wb, sheet_name, cols = 1:ncol(table), widths = "auto")
  }

  # Save
  openxlsx::saveWorkbook(wb, filename, overwrite = TRUE)

  message(paste0("Table exported to: ", filename))
  invisible(filename)
}

#' Export multiple models to Excel
#'
#' @param ... Model objects or data frames
#' @param filename Output filename (.xlsx)
#' @param model_names Character vector of model names (optional)
#'
#' @return Invisibly returns the filename
#' @export
#'
#' @examples
#' \dontrun{
#' mod1 <- glm(outcome ~ x1, family=binomial, data=data)
#' mod2 <- glm(outcome ~ x1 + x2, family=binomial, data=data)
#' export_all_models(mod1, mod2, filename="models.xlsx")
#' }
export_all_models = function(..., filename, model_names = NULL){

  if(!requireNamespace("openxlsx", quietly = TRUE)){
    stop("Package 'openxlsx' is required.")
  }

  arglist = list(...)
  n_models = length(arglist)

  if(is.null(model_names)){
    model_names = paste0("Model", 1:n_models)
  }

  # Create workbook
  wb = openxlsx::createWorkbook()

  # Add each model as a sheet
  for(i in 1:n_models){
    model = arglist[[i]]
    sheet_name = model_names[i]

    # Check if it's a model object or data frame
    if("glm" %in% class(model) || "lm" %in% class(model)){
      model_table = oddf(model)
    } else {
      model_table = model
    }

    openxlsx::addWorksheet(wb, sheet_name)
    openxlsx::writeData(wb, sheet_name, model_table)

    # Style
    header_style = openxlsx::createStyle(
      fontSize = 11,
      fontColour = "#FFFFFF",
      halign = "center",
      fgFill = "#4F81BD",
      border = "TopBottomLeftRight",
      textDecoration = "bold"
    )

    openxlsx::addStyle(wb, sheet_name, header_style, rows = 1,
                      cols = 1:ncol(model_table), gridExpand = TRUE)
    openxlsx::setColWidths(wb, sheet_name, cols = 1:ncol(model_table), widths = "auto")
  }

  # Save
  openxlsx::saveWorkbook(wb, filename, overwrite = TRUE)

  message(paste0(n_models, " model(s) exported to: ", filename))
  invisible(filename)
}
