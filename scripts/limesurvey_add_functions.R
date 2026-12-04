source("local-functions.R")

add_info_testing_procedure_1 = function(df){
    return (df |> add_factor_column(
              "G04Q31", 
              "info_testing_procedure",
              c("AO01","AO02","AO07","AO06","AO05","AO04","AO03", ""),
              c("completely sufficient", "sufficient", "neither insufficient nor sufficient", "insufficient", "completely insufficient", "I don't know", "I prefer not to answer", "Didn't answer the question"),
        TRUE
        )
    )
}

add_info_testing_procedure_2 = function(df){
    return (df |> add_factor_column(
              "G04Q16", 
              "info_testing_procedure",
              c("AO01","AO02","AO03","AO04", ""),
              c("Yes", "No", "I don't know", "I prefer not to answer", "Didn't answer the question")
        )
    )
}

add_info_testing_procedure = function(df, pilot){
    if (pilot==1){
        return(add_info_testing_procedure_1(df))
        }
    if (pilot == 2){
        return(add_info_testing_procedure_2(df))       
        }
}                                         

add_info_urea_test = function(df) {
    return(df |> add_factor_column(
        "G04Q32",
        "info_urea_test",
        c("AO01", "AO02", "AO07", "AO06", "AO05", "AO04", "AO03", "", "AO08"),
        c("completely sufficient", "sufficient", "neither insufficient nor sufficient", "insufficient", "completely insufficient", "I don't know", "I prefer not to answer", "Didn't answer the question", "No H. pylori blood test is being performed"),
        TRUE
    ))
}

add_info_followup = function(df) {
    return(df |> add_factor_column(
        "G04Q33",
        "info_followup",
        c("AO01", "AO02", "AO07", "AO06", "AO05", "AO04", "AO03", ""),
        c("completely sufficient", "sufficient", "neither insufficient nor sufficient", "insufficient", "completely insufficient", "I don't know", "I prefer not to answer", "Didn't answer the question"),
        TRUE
    ))
}

add_info_further_treatment = function(df) {
    return(df |> add_factor_column(
        "G04Q34",
        "info_further_treatment",
        c("AO01", "AO02", "AO07", "AO06", "AO05", "AO04", "AO03", ""),
        c("completely sufficient", "sufficient", "neither insufficient nor sufficient", "insufficient", "completely insufficient", "I don't know", "I prefer not to answer", "Didn't answer the question"),
        TRUE
    ))
}

add_quality_info_1 = function(df) {
    return(df |> add_factor_column(
        "G04Q35",
        "quality_info",
        c("AO02", "AO03", "AO04", "AO05", "AO08", "AO06", "AO07", ""),
        c("Very good", "Good", "Neither good nor poor", "Poor", "Very poor", "I don't know", "I prefer not to answer", "Didn't answer the question"),
        TRUE
    ))
}

add_quality_info_2 = function(df) {
    return(df |> add_factor_column(
            "G04Q17",
        "quality_info",
        c("AO01", "AO02", "AO03", "AO04", "AO05", "AO06", "AO07", ""),
        c("Excellent", "Very good", "Good", "Fair", "Poor", "I don't know", "I prefer not to answer", "Didn't answer the question"),
        TRUE
    ))
}

add_quality_info = function(df, pilot){
    if (pilot==1){
        return(add_quality_info_1(df))
        }
    if (pilot == 2){
        return(add_quality_info_2(df))       
        }
} 

add_postblood_test_explanation = function(df) {
    return(df |> add_factor_column(
        "G04Q17",
        "postblood_test_explanation",
        c("AO02", "AO03", "AO04", "AO05", "AO08", "AO06", "AO07", "AO09", ""),
        c("Very good", "Good", "Neither good nor poor", "Poor", "Very poor", "I don't know", "I prefer not to answer", "I didn’t undergo a blood test", "Didn't answer the question"),
        TRUE
    ))
}

add_blood_test_result = function(df) {
    return(df |> add_factor_column(
        "G04Q29",
        "blood_test_result",
        c("AO01", "AO02", "AO03", "AO04", "AO05", ""),
        c("Positive", "Negative", "I don’t know", "I prefer not to answer", "I didn’t undergo a blood test", "Didn't answer the question")
    ))
}

add_accepted_followup_UBT = function(df) {
    return(df |> add_factor_column(
        "G01Q30",
        "accepted_followup_UBT",
        c("AO01", "AO02", ""),
        c("Yes", "No", "Didn't answer the question")
    ))
}

add_experience_followup_UBT = function(df) {
    return(df |> add_factor_column(
        "G05Q21",
        "experience_followup_UBT",
        c("AO01", "AO02", "AO03", "AO08", "AO07", ""),
        c("No discomfort", "moderate discomfort", "uncomfortable", "I don't know", "I prefer not to answer", "Didn't answer the question"),
        TRUE
    ))
}

add_promptly_UBT = function(df) {
    return(df |> add_factor_column(
        "G05Q23",
        "promptly_UBT",
        c("AO01", "AO02", "AO03", "AO07", ""),
        c("Yes", "No", "I don't know", "I prefer not to answer", "Didn't answer the question")
    ))
}

add_treatment_explanation_findings_1 = function(df) {
    return(df |> add_factor_column(
        "G05Q22",
        "treatment_explanation_findings",
        c("AO01", "AO02", "AO03", "AO04", "AO05", "AO06", "AO07", ""),
        c("Very good", "Good", "Neither good nor poor", "Poor", "Very poor", "I don't know", "I prefer not to answer", "Didn't answer the question"),
        TRUE
    ))
}

add_treatment_explanation_findings_2 = function(df) {
    return(df |> add_factor_column(
        "G05Q20",
        "treatment_explanation_findings",
        c("AO01", "AO02", "AO03", "AO04", "AO05", "AO06", "AO07", ""),
        c("Excellent", "Very good", "Good", "Fair", "Poor", "I don't know", "I prefer not to answer", "Didn't answer the question"),
        TRUE
    ))
}

add_treatment_explanation_findings = function(df, pilot){
    if (pilot==1){
        return(add_treatment_explanation_findings_1(df))
        }
    if (pilot == 2){
        return(add_treatment_explanation_findings_2(df))       
        }
} 


add_UBT_result = function(df) {
    return(df |> add_factor_column(
        "G05Q20",
        "UBT_result",
        c("AO01", "AO02", "AO06", "AO07", ""),
        c("Positive", "Negative", "I don't know", "I prefer not to answer", "Didn't answer the question")
    ))
}

add_agreed_treatment = function(df) {
    return(df |> add_factor_column(
        "G05Q19",
        "agreed_treatment",
        c("AO01", "AO02", "AO03", "AO06", ""),
        c("Yes", "No", "I don't know", "I prefer not to answer", "Didn't answer the question")
    ))
}

add_experience_treatment_procedure_1 = function(df) {
    return(df |> add_factor_column(
        "G06Q25",
        "experience_treatment_procedure",
        c("AO01", "AO02", "AO03", "AO04", "AO05", ""),
        c("No discomfort", "Moderate discomfort", "Uncomfortable", "I don't know", "I prefer not to answer", "Didn't answer the question"),
        TRUE
    ))
}

add_experience_treatment_procedure_2 = function(df) {
    return(df |> add_factor_column(
        "G05Q19",
        "experience_treatment_procedure",
        c("AO01","AO02","AO03","AO04","AO05","AO06", ""),
        c("No pain/discomfort", "Slight pain/discomfort", "Moderate pain/discomfort", "Severe pain/discomfort", "I don't know", "I prefer not to answer", "Didn't answer the question"),
        TRUE
    ))
}

add_experience_treatment_procedure = function(df, pilot){
    if (pilot==1){
        return(add_experience_treatment_procedure_1(df))
        }
    if (pilot == 2){
        return(add_experience_treatment_procedure_2(df))       
        }
}   


add_promptly_treatment = function(df) {
    return(df |> add_factor_column(
        "G06Q24",
        "promptly_treatment",
        c("AO01", "AO02", "AO03", "AO04", ""),
        c("Yes", "No", "I don't know", "I prefer not to answer", "Didn't answer the question")
    ))
}

add_willing_formore_tests_1 = function(df) {
    return(df |> add_factor_column(
        "G07Q38",
        "willing_formore_tests",
        c("AO01", "AO02", "AO03", "AO04", "AO05", "AO06", ""),
        c("Most likely", "Likely", "Unsure", "Unlikely", "Very unlikely", "I prefer not to answer", "Didn't answer the question"),
        TRUE
    ))
}

add_willing_formore_tests_2 = function(df) {
    return(df |> add_factor_column(
        "G05Q21",
        "willing_formore_tests",
        c("AO01", "AO02", "AO03", "AO04", "AO05", "AO06", "AO07", ""),
        c("I certainly would", "I most likely would", "I likely would", "I’m unsure", "It is unlikely that I would", "It is very unlikely that I would", "I prefer not to answer", "Didn't answer the question"),
        TRUE
    ))
}


add_willing_formore_tests = function(df, pilot){
    if (pilot==1){
        return(add_willing_formore_tests_1(df))
        }
    if (pilot == 2){
        return(add_willing_formore_tests_2(df))       
        }
} 

add_appropriately_contacted = function(df) {
    return(df |> add_factor_column(
        "G07Q42",
        "appropriately_contacted",
        c("AO01", "-oth-", "AO02", "AO03", ""),
        c("Yes", "Other", "I don't know", "I prefer not to answer", "Didn't answer the question")
    ))
}

frequency_table <- function(df, variable) {

  x <- df[[variable]]

  dplyr::tibble(response = x) |>
    dplyr::count(response, .drop = FALSE) |>
    dplyr::mutate(
      percentage = round(n / nrow(df) * 100, 1)
    ) |>
    dplyr::rename(
      Category = response,
      Count = n,
      `Percentage (%)` = percentage
    )
}