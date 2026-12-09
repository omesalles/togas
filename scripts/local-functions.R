janitor_table <- function(df, var1, var2 = "participation") {
  
  df |>
    janitor::tabyl(
      !!rlang::sym(var1),
      !!rlang::sym(var2)
    ) |>
    janitor::adorn_totals("row")
}

add_factor_column <- function(df, source_varname, target_varname, the_levels, the_labels, the_order=FALSE) {
  df <- df |>
    dplyr::mutate(
      "{target_varname}" := factor(
        .data[[source_varname]],
        levels = the_levels,
        labels = the_labels,
        ordered = the_order
      )
    )
  
  return(df)
}

add_participation = function(df){
    return (df |> add_factor_column(
        "G01Q02",
        "participation",
        c("AO01", "AO02", ""),
        c("Participated", "Didn't participate","Didn't answer the question")
        )
      )
}

add_age = function(df){
    return (df |> add_factor_column(
        "G02Q07", 
        "age", 
        c("AO02","AO03","AO04","AO05","AO06","AO07", "AO01",""),
        c("50-54", "55-59", "60-64", "65-69", "70+", "I prefer not to answer", "Didn't answer the question",  "Didn't answer the question"),
        TRUE)
      )
}

add_gender = function(df){
    return (df |> add_factor_column(
        "G02Q08", 
        "gender", 
        c("AO02", "AO01", "AO03", "AO04", ""),
        c("Female", "Male", "Diverse/Non-binary", "I prefer not to answer", "Didn't answer the question")
        )
      )
}

add_education = function(df){
    return (df |> add_factor_column(
          "G02Q09", 
          "education",
          c("AO06", "AO05", "AO04", "AO02", "AO03", "AO01", "AO07", "AO08", ""),
          c("Higher education (bachelor’s degree or higher)", 
            "Higher education (bachelor’s degree or higher)", 
            "High school or vocational",
            "Primary/did not finish high school", "High school or vocational", 
            "Primary/did not finish high school",
            "Higher education (bachelor’s degree or higher)", "I prefer not to answer", "Didn't answer the question"),
        TRUE
        )
    )
}

add_health = function(df){
    return (df |> add_factor_column(
              "G02Q10", 
              "health",
              c("AO01","AO02","AO03","AO04","AO05","AO06","AO07", ""),
              c("Excellent", "Good", "Neither good or bad", "Bad", "Very bad", "I don't know", "I prefer not to respond", "Didn't answer the question"),
        TRUE
        )
    )
}

add_knowing = function(df){
    return (df |> add_factor_column(
          "G03Q11", 
          "knowing",
          c("AO02","AO05","AO03","AO04", ""),
          c("No", "Yes", "I don’t know ", "I prefer not to answer", "Didn't answer the question")
        )
    )
}

add_family_history <- function(df, pilot) {
  
  source_varname <- dplyr::case_when(
    pilot == 1 ~ "G03Q13",
    pilot == 2 ~ "G03Q11",
    TRUE ~ NA_character_
  )
  
  if (is.na(source_varname)) {
    stop("pilot must be either 1 or 2.")
  }
  
  add_factor_column(
    df,
    source_varname,
    "family_history",
    c("-oth-", "AO02", "AO03", "AO04", ""),
    c(
      "Other",
      "No",
      "I don't know",
      "I prefer not to answer",
      "Didn't answer the question"
    )
  )
}

add_awareness_GC_1 <- function(df) {
  return (
      add_factor_column(
        df,
        "G03Q14",
        "awareness_GC",
        c("AO02","AO05","AO03","AO04", ""),
        c("No", "Yes", "I don’t know", "I prefer not to answer", "Didn't answer the question")
      )
  )
}

add_awareness_GC_2 <- function(df) {
  return (
      add_factor_column(
        df,
        "G03Q12",
        "awareness_GC",
        c("AO02", "AO01", "AO03", "AO04", ""),
        c("No", "Yes", "I don’t know", "I prefer not to answer", "Didn't answer the question")
      )
    )
}

add_awareness_GC <- function(df, pilot) {
  if (pilot==1) {
    return (add_awareness_GC_1(df))
  } else if (pilot==2) {
    return (add_awareness_GC_2(df))      
  }
}

add_country <- function(df, pilot) {
  
  if (pilot == 2) {
    levels <- c("en", "nl", "fr", "de", "lv", "pt", "lt", "es", "")
    
    labels <- c(
      "Ireland", "Netherlands", "France", "Germany",
      "Latvia", "Portugal", "Lithuania", "Spain",
      "Didn't answer the question"
    )
    
  } else if (pilot == 1) {
    levels <- c("sl", "ro", "en", "hr", "lv", "")
    
    labels <- c(
      "Slovenia", "Romania", "Ireland", "Croatia", "Latvia",
      "Didn't answer the question"
    )
    
  } else {
    stop("pilot must be either 1 or 2.")
  }
  
  add_factor_column(
    df,
    "startlanguage",
    "country",
    levels,
    labels
  )
}

add_awareness_pilory = function(df){
    return (df |> add_factor_column(
              "G03Q12", 
              "awareness_pilory",
              c("AO01","AO02","AO03","AO04", ""),
              c("Yes", "No", "I don't know", "I prefer not to answer", "Didn't answer the question")
        )
    )
}

add_prior_pilory = function(df){
    return (df |> add_factor_column(
              "G03Q15", 
              "prior_pilory",
              c("AO01","-oth-", "AO02","AO03", ""),
              c("No", "Other", "I don’t know", "I prefer not to answer", "Didn't answer the question")
        )
    )
}


add_prior_endoscopy = function(df){
    return (df |> add_factor_column(
              "G03Q13", 
              "prior_endoscopy",
              c("AO01","AO02","AO03","AO04", ""),
              c("Yes", "No", "I don’t know", "I prefer not to answer", "Didn't answer the question")
        )
    )
}

add_prior_GC_testing = function(df){
    return (df |> add_factor_column(
              "G03Q14", 
              "prior_GC_testing",
              c("AO02","-oth-", "AO03","AO04", ""),
              c("No", "Other", "I don’t know", "I prefer not to answer", "Didn't answer the question")
        )
    )
}

add_recommendation_1 = function(df){
    return (
        df |>
      dplyr::mutate(
        recommendation = factor(
            G07Q40,
            levels=c("AO01","AO02","AO03","AO04","AO05", ""),
            labels=c("I would strongly recommend H. pylori testing and treatment", "I would recommend H. pylori testing and treatment", "I would not recommend H. pylori testing and treatment", "I don’t know", "I prefer not to answer", "Didn't answer"),
            ordered = TRUE
        ),
        recommendation_bin = factor(
          dplyr::recode_values(
            G07Q40,
            c("AO01", "AO02") ~ "recommend",
            "AO03" ~ "not recommend",
            c("AO04","AO05", "")   ~ "Didn't answer",
          ),
          levels = c(
            "recommend",
            "not recommend",
              "Didn't answer"
          )
        )
      ) 
        )
    }

add_recommendation = function(df, pilot){
    if (pilot == 1) {
        return (
            add_recommendation_1(df)
        )
        }
    if (pilot == 2){
        return (
            df |>
              dplyr::mutate(
                recommendation = dplyr::case_when(
                  G05Q22_SQ006 == "Y" ~ "not recommend",
                  G05Q22_SQ002 == "Y" ~ "recommend",
                  TRUE ~ "Didn't answer"
                ),
                recommendation_bin = dplyr::case_when(
                  recommendation %in% c("recommend", "not recommend") ~ recommendation,
                  TRUE ~ NA_character_
                )
              )
            )
        }
    }

add_willingness_1 = function(df){
    return (
        df |>
          dplyr::mutate(
            willingness = dplyr::recode_values(
              G07Q41,
              "AO01" ~ "Most likely",
              "AO02" ~ "Likely",
              c("AO03", "AO04", "AO05") ~ "Unsure/Unlikely",
              "AO06" ~ "I prefer not to answer",
                "" ~ "Didn't answer"
            ),
            willingness = factor(
              willingness,
              levels = c(
                "Most likely",
                "Likely",
                "Unsure/Unlikely",
                "I prefer not to answer",
                "Didn't answer"
              ),
              ordered = TRUE
            ),
            willingness_bin = dplyr::recode_values(
              G07Q41,
              c("AO01", "AO02") ~ "willing",
              c("AO03", "AO04", "AO05") ~ "not willing",
                "" ~ "Didn't answer"
            ),
            willingness_bin = factor(
              willingness_bin,
              levels = c("willing", "not willing", "Didn't answer")
            )
          )        
        )
    }

add_willingness = function(df, pilot){
    if (pilot == 1) {
        return (
            add_willingness_1(df)
        )
    }
    if (pilot == 2){
        return (
            df |> dplyr::mutate(
                willingness = dplyr::recode_values(G05Q23, 
                    c("AO01", "AO02") ~ "Most likely", 
                    "AO03" ~ "Likely",
                    c("AO04", "AO05", "AO06") ~ "Unsure/Unlikely",
                    "AO07" ~ "I prefer not to answer",
                    "" ~ "Didn't answer"),
                willingness = factor(
                  willingness,
                  levels = c(
                    "Most likely",
                    "Likely",
                    "Unsure/Unlikely",
                    "I prefer not to answer",
                    "Didn't answer"
                  ),
                  ordered = TRUE
                ),
                willingness_bin = dplyr::recode_values(G05Q23, 
                                                c("AO01", "AO02", "AO03") ~ "willing", 
                                                c("AO04", "AO05","AO06") ~ "not willing",
                                                c("AO07", "") ~ "Didn't answer"))
        )
        }
    }

add_satisfaction_1 = function(df)
    {
    return(
        df |>
          dplyr::mutate(
            satisfaction = factor(
              dplyr::recode_values(
                G07Q39,
                c("AO01", "AO02") ~ "Satisfied/Very satisfied",
                "AO03" ~ "Neither",
                c("AO04", "AO05") ~ "Not satisfied",
                c("AO06", "AO07") ~ "I don't know/I prefer not to answer",
                  "" ~ "Didn't answer"
              ),
              levels = c(
                "Satisfied/Very satisfied",
                "Neither",
                "Not satisfied",
                "I don't know/I prefer not to answer",
                "Didn't answer"
              ),
              ordered = TRUE
            ),
        
            satisfaction_bin = factor(
              dplyr::recode_values(
                G07Q39,
                c("AO01", "AO02") ~ "satisfied",
                c("AO03", "AO04", "AO05") ~ "not satisfied"
              ),
              levels = c(
                "satisfied",
                "not satisfied"
              )
            )
          )        
        )
    }

add_satisfaction_2 = function(df){
    return (
        df |>
          dplyr::mutate(
            satisfaction = dplyr::case_when(
              G05Q22_SQ001 == "Y" & G05Q22_SQ005 != "Y" ~ 1,
              G05Q22_SQ004 == "Y" & G05Q22_SQ005 != "Y" ~ 2,
              G05Q22_SQ005 == "Y" ~ 3,
              TRUE ~ 4
            ),              
            satisfaction_bin = dplyr::recode_values(
                satisfaction,
                c(1,2) ~ 'satisfied',
                3 ~ 'not satisfied',
                4 ~ "didn't answer"), 
            satisfaction = factor(
              satisfaction,
              levels = c(1, 2, 3, 4),
              labels = c("very satisfied", "satisfied", "disappointed", "Didn't answer"),
            ordered = TRUE        
            ),           
          )        
        )
    }


add_satisfaction = function(df, pilot)
    {
    if (pilot==1){
        return(add_satisfaction_1(df))
        }
    if (pilot == 2){
        return(add_satisfaction_2(df))       
        }
    }


gt_two_way_old <- function(
    df,
    var1,
    var2 = "country",
    the_title,
    the_subtitle = "Number of respondents"
) {

  # Create contingency table
  tab <- df |>
    janitor::tabyl(
      !!rlang::sym(var1),
      !!rlang::sym(var2)
    ) |>
    janitor::adorn_totals(c("row", "col"))

  # Format table
  tab |>
    dplyr::mutate(
      dplyr::across(
        -all_of(var1),
        ~ as.numeric(as.character(.x))
      )
    ) |>
    gt::gt(rowname_col = var1) |>
    gt::tab_header(
      title = the_title,
      subtitle = the_subtitle
    ) |>
    gt::cols_label(
      .list = stats::setNames(
        as.list(names(tab)[-1]),
        names(tab)[-1]
      )
    ) |>
    gt::fmt_number(
      columns = where(is.numeric),
      decimals = 0,
      use_seps = TRUE
    ) |>
    gt::cols_align(
      align = "center",
      columns = everything()
    ) |>
    gt::tab_style(
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_body(
        rows = .data[[var1]] == "Total"
      )
    ) |>
    gt::tab_options(
      table.font.size = 14,
      heading.title.font.size = 18,
      heading.title.font.weight = "bold",
      table.border.top.width = gt::px(2),
      table.border.bottom.width = gt::px(2),
      row.striping.include_table_body = TRUE
    )
}

gt_two_way <- function(
    df,
    var1,
    var2 = "country",
    the_title,
    the_subtitle = "Number of respondents"
) {

  # Create contingency table
  tab <- df |>
    janitor::tabyl(
      !!rlang::sym(var1),
      !!rlang::sym(var2)
    ) |>
    janitor::adorn_totals(c("row", "col"))

  # Identify count columns (excluding the row variable)
  count_cols <- names(tab)[-1]

  # Format table and add percentages
  tab |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(count_cols),
        ~ as.numeric(as.character(.x))
      )
    ) |>
    dplyr::mutate(
      Percentage = dplyr::if_else(
        .data[[var1]] == "Total",
        100,
        .data[["Total"]] / sum(.data[["Total"]][.data[[var1]] != "Total"], na.rm = TRUE) * 100          
      )
    ) |>
    gt::gt(rowname_col = var1) |>
    gt::tab_header(
      title = the_title,
      subtitle = the_subtitle
    ) |>
    gt::cols_label(
      .list = stats::setNames(
        as.list(c(count_cols, "Percentage")),
        c(count_cols, "Percentage")
      )
    ) |>
    gt::fmt_number(
      columns = dplyr::all_of(count_cols),
      decimals = 0,
      use_seps = TRUE
    ) |>
    gt::fmt_percent(
      columns = "Percentage",
      decimals = 1,
      scale_values = FALSE
    ) |>
    gt::cols_align(
      align = "center",
      columns = everything()
    ) |>
    gt::tab_style(
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_body(
        rows = .data[[var1]] == "Total"
      )
    ) |>
    gt::tab_options(
      table.font.size = 14,
      heading.title.font.size = 18,
      heading.title.font.weight = "bold",
      table.border.top.width = gt::px(2),
      table.border.bottom.width = gt::px(2),
      row.striping.include_table_body = TRUE
    )
}

gt_three_way <- function(
    df,
    var1,
    var2,
    var3,
    the_title,
    the_subtitle = "Number of respondents"
) {

  # Two-way contingency table
  if (is.null(var3)) {

    tab <- df |>
      janitor::tabyl(
        !!rlang::sym(var1),
        !!rlang::sym(var2)
      ) |>
      janitor::adorn_totals(c("row", "col")) |>
      dplyr::mutate(
        dplyr::across(
          -all_of(var1),
          as.numeric
        )
      )

    return(
      tab |>
        gt::gt(rowname_col = var1) |>
        gt::tab_header(
          title = the_title,
          subtitle = the_subtitle
        ) |>
        gt::fmt_number(
          columns = where(is.numeric),
          decimals = 0,
          use_seps = TRUE
        ) |>
        gt::cols_align(
          align = "center",
          columns = everything()
        ) |>
        gt::tab_options(
          table.font.size = 14,
          heading.title.font.size = 18,
          heading.title.font.weight = "bold",
          row.striping.include_table_body = TRUE
        )
    )
  }

  # Three-way contingency table
  tab <- df |>
    dplyr::count(
      .data[[var3]],
      .data[[var1]],
      .data[[var2]],
      name = "n"
    ) |>
    tidyr::pivot_wider(
      names_from = all_of(var2),
      values_from = n,
      values_fill = 0
    )

  # Add row totals within each var3 group
  tab <- tab |>
    dplyr::mutate(
      Total = rowSums(
        dplyr::across(where(is.numeric))
      )
    )

  # Add a total row within each var3 group
  tab <- tab |>
    dplyr::group_by(.data[[var3]]) |>
    dplyr::group_modify(~ dplyr::bind_rows(
      .x,
      .x |>
        dplyr::summarise(
          dplyr::across(
            where(is.numeric),
            sum
          )
        ) |>
        dplyr::mutate(
          !!var1 := "Total"
        )
    )) |>
    dplyr::ungroup()

  tab |>
    gt::gt(groupname_col = var3, rowname_col = var1) |>
    gt::tab_header(
      title = the_title,
      subtitle = the_subtitle
    ) |>
    gt::fmt_number(
      columns = where(is.numeric),
      decimals = 0,
      use_seps = TRUE
    ) |>
    gt::cols_align(
      align = "center",
      columns = everything()
    ) |>
    gt::tab_style(
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_body(
        rows = .data[[var1]] == "Total"
      )
    ) |>
    gt::tab_options(
      table.font.size = 14,
      heading.title.font.size = 18,
      heading.title.font.weight = "bold",
      table.border.top.width = gt::px(2),
      table.border.bottom.width = gt::px(2),
      row.striping.include_table_body = TRUE
    )
}


gt_three_way_percentage <- function(
    df,
    var1,
    var2,
    var3,
    the_title,
    the_subtitle = "Percentage of total respondents"
) {

  # Two-way contingency table
  if (is.null(var3)) {

    tab <- df |>
      janitor::tabyl(
        !!rlang::sym(var1),
        !!rlang::sym(var2)
      ) |>
      janitor::adorn_totals(c("row", "col")) |>
      dplyr::mutate(
        dplyr::across(
          -all_of(var1),
          as.numeric
        )
      )

    # Calculate percentages using grand total
    grand_total <- tab |>
      dplyr::filter(.data[[var1]] == "Total") |>
      dplyr::pull(Total)

    tab <- tab |>
      dplyr::mutate(
        dplyr::across(
          -all_of(var1),
          ~ .x / grand_total
        )
      )

    return(
      tab |>
        gt::gt(rowname_col = var1) |>
        gt::tab_header(
          title = the_title,
          subtitle = the_subtitle
        ) |>
        gt::fmt_percent(
          columns = where(is.numeric),
          decimals = 1
        ) |>
        gt::cols_align(
          align = "center",
          columns = everything()
        ) |>
        gt::tab_style(
          style = gt::cell_text(weight = "bold"),
          locations = gt::cells_body(
            rows = .data[[var1]] == "Total"
          )
        ) |>
        gt::tab_options(
          table.font.size = 14,
          heading.title.font.size = 18,
          heading.title.font.weight = "bold",
          row.striping.include_table_body = TRUE
        )
    )
  }

  # Three-way contingency table
  tab <- df |>
    dplyr::count(
      .data[[var3]],
      .data[[var1]],
      .data[[var2]],
      name = "n"
    ) |>
    tidyr::pivot_wider(
      names_from = all_of(var2),
      values_from = n,
      values_fill = 0
    )

  # Add row totals within each var3 group
  tab <- tab |>
    dplyr::mutate(
      Total = rowSums(
        dplyr::across(where(is.numeric))
      )
    )

  # Add total row within each var3 group
  tab <- tab |>
    dplyr::group_by(.data[[var3]]) |>
    dplyr::group_modify(~ dplyr::bind_rows(
      .x,
      .x |>
        dplyr::summarise(
          dplyr::across(
            where(is.numeric),
            sum
          )
        ) |>
        dplyr::mutate(
          !!var1 := "Total"
        )
    )) |>
    dplyr::ungroup()

  # Calculate grand total (excluding subtotal rows)
  grand_total <- tab |>
    dplyr::filter(.data[[var1]] == "Total") |>
    dplyr::pull(Total) |>
    sum()

  # Convert all counts to percentages of grand total
  tab <- tab |>
    dplyr::mutate(
      dplyr::across(
        where(is.numeric),
        ~ .x / grand_total
      )
    )

  # Format table
  tab |>
    gt::gt(groupname_col = var3, rowname_col = var1) |>
    gt::tab_header(
      title = the_title,
      subtitle = the_subtitle
    ) |>
    gt::fmt_percent(
      columns = where(is.numeric),
      decimals = 1
    ) |>
    gt::cols_align(
      align = "center",
      columns = everything()
    ) |>
    gt::tab_style(
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_body(
        rows = .data[[var1]] == "Total"
      )
    ) |>
    gt::tab_options(
      table.font.size = 14,
      heading.title.font.size = 18,
      heading.title.font.weight = "bold",
      table.border.top.width = gt::px(2),
      table.border.bottom.width = gt::px(2),
      row.striping.include_table_body = TRUE
    )
}