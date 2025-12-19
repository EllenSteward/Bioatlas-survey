library(ggplot2)
library(dplyr)
library(labelled)
library(gtsummary)
library(viridis)
library(tidyverse)
library(janitor)
library(knitr)
library(kableExtra)
library(scales)
library(whoville)
library(wbstats)
library(getTBinR)
library(geomtextpath)
library(forcats)
library(gt)
library(flextable)
library(bstfun)

#read in csv file
qualsurv <- read.csv("19thDecSurveyResults.csv", header = TRUE)

#remove the second row (as it is just import IDs), change blank cells to NA, remove the respondent filled the survey out wrong, filter out those who didnt actually answer the survey, and create new categories for roles
qualsurv <- qualsurv[-2, ]
qualsurv[qualsurv == ""] <- NA
qualsurv <- qualsurv %>%
  filter(ResponseId != "R_5qy0XMAteXd0Izd")
qualsurv <- qualsurv %>%
  mutate(Progress = as.numeric(Progress)) %>%
  filter((Progress >= 19 & !is.na(QID14_1)) | is.na(Progress))
qualsurv <- qualsurv %>%
  mutate(
    QID4 = str_remove(QID4, ",Other \\(please specify\\)"),  
    QID4 = str_remove(QID4, "Other \\(please specify\\)")) %>%
  mutate(QID4 = QID4 %>%
           str_replace_all("Clinician / Practitioner", "Clinician") %>%
           str_replace_all("Research \\(Public Health / Epidemiology\\)", "Research (Epidemiology)") %>%
           str_replace_all("Research \\(Biomedical Sciences / Pharmacology / Drug Discovery\\)", "Research (Discovery)") %>%
           str_replace_all("Industry / Test Developer", "Industry") %>%
           str_replace_all("Research \\(Social Science\\)", "Research (Epidemiology)") %>%
           str_replace_all("Policymaker / Programme Implementer", "Policy / Programme") %>%
           str_replace_all("Not for Profit / Community Member or Advocate / Lived Experience", "Not for Profit / Community")) %>%
  mutate(
    new_category = case_when(
      QID4_8_TEXT == "Clinical Microbiologist" ~ "Clinician",
      QID4_8_TEXT == "TEchnical advisor" ~ "Policy / Programme",
      QID4_8_TEXT == "Nonprofit Biotech " ~ "Industry",
      QID4_8_TEXT == "TB Survivor and leader of the network of TB Survivors " ~ "Not for Profit / Community",
      QID4_8_TEXT == "i am also a clinician" ~ "Clinician",
      TRUE ~ NA_character_)) %>%
  rowwise() %>%
  mutate(
    QID4 = case_when(
      !is.na(new_category) & QID4 == "" ~ new_category,
      !is.na(new_category) & !str_detect(QID4, fixed(new_category)) ~ paste0(QID4, ",", new_category),
      TRUE ~ QID4)) %>%
  ungroup() %>%
  select(-new_category)

#removing duplicate roles
qualsurv <- qualsurv %>%
  rowwise() %>%
  mutate(QID4 = ifelse(!is.na(QID4) & QID4 != "", 
                       paste(unique(unlist(strsplit(QID4, ",\\s*"))), collapse = ","),
                       QID4)) %>%
  ungroup()

#create a copy of this version of the survey
origionalsurv <- qualsurv

#number of individuals with multiple roles (removing 1 to account for the row with descriptions)
multipleroles <- (sum(grepl(",", origionalsurv$QID4)) -1)

#defining question mappings that can be used in figures
question_labels <- list(
  infection = c(
    "QID14_1" = "Exposure",
    "QID14_2" = "Current infection",
    "QID14_3" = "Progression"),
  disease = c(
    "QID15_1" = "\"Ruling out\" \ndisease",
    "QID15_2" = "Evidence of \ndisease",
    "QID15_3" = "Asymptomatic \ntreatment",
    "QID15_4" = "Infectiousness",
    "QID15_5" = "Drug resistance"),
  treatment = c(
    "QID17_1" = "Baseline treatment \nstratification",
    "QID17_2" = "On-treatment monitoring",
    "QID17_3" = "Test-of-cure"),
  postTB = c(
    "QID18_1" = "PTLD",
    "QID18_2" = "Relapse or re-infection"),
  infection_priority = c(
    "QID20_1" = "Exposure",
    "QID20_2" = "Current infection",
    "QID20_3" = "Progression"),
  disease_priority = c(
    "QID20_4" = "\"Ruling out\" \ndisease",
    "QID20_5" = "Evidence of \ndisease",
    "QID20_6" = "Asymptomatic \ntreatment",
    "QID20_7" = "Infectiousness",
    "QID20_8" = "Drug resistance"),
  treatment_priority = c(
    "QID20_9" = "Baseline treatment \nstratification",
    "QID20_10" = "On-treatment monitoring",
    "QID20_11" = "Test-of-cure"),
  postTB_priority = c(
    "QID20_12" = "PTLD",
    "QID20_13" = "Relapse or re-infection"),
  prioritisation = c(
    "QID27_1" = "Readiness",
    "QID27_2" = "Scientific Validity",
    "QID27_3" = "Clinical Impact",
    "QID27_4" = "Relevance",
    "QID27_5" = "Implementation \nFeasibility"))

all_question_labels_agree <- c(question_labels$infection, question_labels$disease, question_labels$treatment, question_labels$postTB)

all_question_labels <- c(question_labels$infection_priority, question_labels$disease_priority, question_labels$treatment_priority, question_labels$postTB_priority)

use_case_categories <- tribble(
  ~use_case, ~category,
  "Exposure", "Infection",
  "Current infection", "Infection",
  "Progression", "Infection",
  "\"Ruling out\" \ndisease", "Disease",
  "Evidence of \ndisease", "Disease",
  "Asymptomatic \ntreatment", "Disease",
  "Infectiousness", "Disease",
  "Drug resistance", "Disease",
  "Baseline treatment \nstratification", "Treatment",
  "On-treatment monitoring", "Treatment",
  "Test-of-cure", "Treatment",
  "PTLD", "Post-TB",
  "Relapse or re-infection", "Post-TB"
)

#Create a WHO regions column (first getting the iso3 codes and then the corresponding WHO region)
qualsurv <- qualsurv %>%
  slice(-1) %>%
  rowwise() %>%
  mutate(
    isocode = if(is.na(QID1218907024)) NA_character_ else names_to_code(QID1218907024),
    who_region = if(is.na(isocode)) NA_character_ else iso3_to_regions(isocode, "who_region")) %>%
  ungroup() %>%
  mutate(who_region = recode(who_region,
                             "AFR" = "African Region",
                             "AMR" = "Region of the Americas",
                             "EMR" = "Eastern Mediterranean Region",
                             "EUR" = "European Region",
                             "SEAR" = "South-East Asia Region",
                             "WPR" = "Western Pacific Region"))

#Income levels for each country from the world bank package and then joining this with the df
wb_income <- wb_countries() %>%
  select(iso3c, income_level)

qualsurv <- qualsurv %>%
  left_join(wb_income, by = c("isocode" = "iso3c"))

qualsurv <- qualsurv %>%
  mutate(income_level = case_when(
    income_level == "Low income" | income_level == "Lower middle income" | income_level == "Upper middle income" ~ "LMIC",
    TRUE ~ "High Income"
  ))

#Getting tb data for each country and then joining the most recent years data to the df
tb_data <- get_tb_burden(verbose = FALSE)

tb_burden_df <- tb_data %>%
  filter(year == max(tb_data$year)) %>%
  select(iso3, e_inc_100k) %>%  
  mutate(tb_burden = case_when(
    e_inc_100k >= 40 ~ "High to Very High (≥40)",
    TRUE ~ "Low to Medium (<40)"))

qualsurv <- qualsurv %>%
  left_join(tb_burden_df, by = c("isocode" = "iso3"))

#getting the data ready to make the participant characteristics table
survchar <- qualsurv %>%
  rename(Role = "QID4", Country = "QID1218907024", Gender = "QID52") %>% 
  mutate(Country = recode(Country, "United Kingdom of Great Britain and Northern Ireland" = "UK")) %>%
  mutate(across(c(Country, Gender, who_region, income_level, tb_burden), as.factor)) %>%
  mutate(tb_burden = fct_relevel(tb_burden, "Low to Medium (<40)", "High to Very High (≥40)")) 

#creating a list of the different roles
all_roles <- unique(unlist(strsplit(survchar$Role, ",")))

#creating a set of binary indicators for the roles
for (role in all_roles) {
  survchar[make.names(role)] <- grepl(role, survchar$Role, fixed = TRUE)}

#saves the names of the columns created and creates a list of labels to be used in the summary table
role_vars <- paste0(make.names(all_roles))
role_labels <- as.list(setNames(all_roles, role_vars))
all_labels <- c(role_labels, 
                list(who_region = "WHO Region", 
                     income_level = "Country Income Level", 
                     tb_burden = "Country TB Incidence per 100k"))

#create summary table (grouping the binary role variables)
summarytable <- survchar %>%
  select(all_of(role_vars), Gender, who_region, income_level, tb_burden) %>%
  tbl_summary(
    label = all_labels,
    missing_text = "Not Specified",
    digits = list(all_categorical() ~ c(0, 0))) %>%
  modify_header(label = "Stakeholder Characteristics") 

summarytable <- add_variable_grouping(
  summarytable,
  "Role" = role_vars)

summarytable

#participant characteristics bar chart function
create_bar_chart <- function(data, var_name, x_axis) {
  data %>%
    ggplot(aes(x = .data[[var_name]], fill = .data[[var_name]])) +  
    geom_bar() +
    geom_text(stat = "count", 
              aes(label = percent(after_stat(count)/sum(after_stat(count)))),
              size = 2.5, hjust = -0.2) +
    scale_fill_viridis_d(na.value = "gray", option ="C") + 
    theme_minimal() +
    coord_flip() +
    scale_y_continuous(expand = expansion(mult = c(0, 0.3))) +  
    labs(x=x_axis, y = "Count") +
    theme(
      legend.position = "none",
      axis.title.x = element_text(size = 8),  
      axis.title.y = element_text(size = 8),
      axis.text.x = element_text(size = 7),      
      axis.text.y = element_text(size = 5.5))}

genderbar <- create_bar_chart(survchar, "Gender", "Gender")
genderbar

countrybar <- create_bar_chart(survchar, "Country", "Country")
countrybar

regionbar <- create_bar_chart(survchar, "who_region", "WHO Region")
regionbar

incomebar <- create_bar_chart(survchar, "income_level", "Income Level")
incomebar

tbbar <- create_bar_chart(survchar, "tb_burden", "TB Incidence per 100k")
tbbar

# For role it's different as multiple columns are used
role_counts <- sapply(survchar[role_vars], sum, na.rm = TRUE)
role_percentages <- role_counts / nrow(survchar)

plot_data <- data.frame(
  Role = all_roles,
  Count = role_counts,
  Percentage = role_percentages)

rolebar <- plot_data %>%
  ggplot(aes(x = Role, y = Count, fill = Role)) +  
  geom_bar(stat = "identity") +
  geom_text(
    aes(label = percent(Percentage)),
    size = 2.5, hjust = -0.2) +
  scale_fill_viridis_d(na.value = "gray", option = "C") + 
  theme_minimal() +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.3))) +  
  labs(x = "Role", y = "Count") +
  theme(
    legend.position = "none",
    axis.title.x = element_text(size = 8),  
    axis.title.y = element_text(size = 8),
    axis.text.x = element_text(size = 7),      
    axis.text.y = element_text(size = 5.5))

rolebar

##visualisations of response for agreement level of each statement
response_levels <- c("Strongly agree", "Somewhat agree", "Neither agree nor disagree", 
                     "Somewhat disagree", "Strongly disagree")

create_agreement_plot <- function(data, question_prefix, agree_criteria, custom_labels, x_axis) {
  response_counts <- data %>%
    pivot_longer(
      cols = starts_with(question_prefix),
      names_to = "question",
      values_to = "response") %>%
    filter(!is.na(response)) %>%
    mutate(response = factor(response, levels = response_levels)) %>%
    count(question,response)
  
  agree_percentages <- response_counts %>%
    mutate(is_agree = response %in% agree_criteria) %>%
    group_by(question) %>%
    mutate(total_responses = sum(n)) %>%
    filter(is_agree) %>%
    summarize(
      agree_count = sum(n),
      total_responses = first(total_responses),
      percent_agree = round(agree_count / total_responses * 100, 1))
  
  p <- ggplot(response_counts, aes(x = question, y = n, fill = response)) +
    geom_col(position = "dodge", width = 0.5) +
    scale_fill_viridis_d(option = "C")  + 
    geom_text(
      data = agree_percentages,
      aes(x = question, y = max(response_counts$n) + 1, label = paste0(percent_agree, "% agree")),
      size = 2, inherit.aes = FALSE) + 
    labs(x = x_axis, y = "Count", fill = "Response *") +
    theme_minimal() +
    scale_x_discrete(labels = custom_labels) +
    theme(axis.text.x = element_text(size = 5),
          legend.title = element_text(size = 7),  
          legend.text = element_text(size = 6),
          axis.title.x = element_text(size = 7),  
          axis.title.y = element_text(size = 7),      
          axis.text.y = element_text(size = 7))
  
  return(p)
}

#infection
infectionplot <- create_agreement_plot(
  data = qualsurv,
  question_prefix = "QID14_",
  agree_criteria = c("Somewhat agree", "Strongly agree"),
  custom_labels = question_labels$infection,
  x_axis = "Use Case")

infectionplot

#disease
diseaseplot <- create_agreement_plot(
  data = qualsurv,
  question_prefix = "QID15_",
  agree_criteria = c("Somewhat agree", "Strongly agree"),
  custom_labels = question_labels$disease,
  x_axis = "Use Case")

diseaseplot

#treatment
treatmentplot <- create_agreement_plot(
  data = qualsurv,
  question_prefix = "QID17_",
  agree_criteria = c("Somewhat agree", "Strongly agree"),
  custom_labels = question_labels$treatment,
  x_axis = "Use Case")

treatmentplot

#Post treatment
posttreatmentplot <- create_agreement_plot(
  data = qualsurv,
  question_prefix = "QID18_",
  agree_criteria = c("Somewhat agree", "Strongly agree"),
  custom_labels = question_labels$postTB,
  x_axis = "Use Case")

posttreatmentplot

#stacked plot for %agree 
  response_counts <- qualsurv %>%
    pivot_longer(
      cols = starts_with(c("QID14_", "QID15_", "QID17_", "QID18_")),
      names_to = "question",
      values_to = "response") %>%
    filter(!is.na(response)) %>%
    mutate(response = factor(response, levels = response_levels)) %>%
    count(question,response)
  
  agree_percentages_separate <- response_counts %>%
    group_by(question) %>%
    mutate(total_responses = sum(n)) %>%
    ungroup() %>%
    filter(response %in% c("Strongly agree", "Somewhat agree")) %>%
    mutate(percent = round(n / total_responses * 100, 1)) %>%
    mutate(question = fct_rev(question))
  
  stackedplot <- ggplot(agree_percentages_separate, aes(x = question, y = percent, fill = response)) +
    geom_bar(stat = "identity", position = "stack", alpha = 1, colour = "white") +
    geom_hline(yintercept=70, lty = 2, colour= 'red') +
    labs(x = "Use Case", y = "% Agree", fill = "Response") +
    theme_minimal() +
    scale_x_discrete(labels = all_question_labels_agree) +
    scale_y_continuous(
      limits = c(0, 100),
      breaks = c(0, 20, 40,60, 70, 80, 100)) +
    scale_fill_manual(values = c(
      "Strongly agree" = "lightseagreen", 
      "Somewhat agree" = "#756bb1")) +
    coord_flip() +
    theme(
      axis.text.x = element_text(hjust = 0.5, vjust = 0.5, size = 7),
      axis.text.y = element_text(size=5),
      legend.title = element_text(size = 7),  
      legend.text = element_text(size = 6),
      axis.title.x = element_text(size = 7), 
      axis.title.y = element_text(size = 7),      
      legend.position = "right", panel.grid = element_blank())
  
  stackedplot

##Table showing agreement per subgroup - where its blue below 70% and red above 70%
  #creating a df that seperates out responses for more than one role
  rolesepdf <- separate_rows(survchar, Role, sep = ",")

  
  overall_agreement <- agree_percentages_separate %>%
    group_by(question) %>%
    summarize(
      percent_overall = sum(percent),  
      .groups = "drop") %>%
    mutate(question_label = all_question_labels_agree[question])
  
  agree_percentages_by_subgroup <- rolesepdf %>%
    pivot_longer(
      cols = starts_with(c("QID14_", "QID15_", "QID17_", "QID18_")),
      names_to = "question",
      values_to = "response") %>%
    filter(!is.na(response)) %>%
    mutate(response = factor(response, levels = response_levels)) %>%
    group_by(Role, question) %>%
    summarize(
      agree_count = sum(response %in% c("Somewhat agree", "Strongly agree")),
      total_responses = n(),
      percent_agree = round(agree_count / total_responses * 100, 1), .groups = "drop") %>%
    mutate(question_label = all_question_labels_agree[question]) %>%
    left_join(
      select(overall_agreement, question, Overall = percent_overall), by = "question") %>%
    pivot_wider(
      id_cols = c(question_label, Overall),  
      names_from = Role,
      values_from = percent_agree)
  
  agree_percentages_by_subgroup <- agree_percentages_by_subgroup %>%
    left_join(use_case_categories, by = c("question_label" = "use_case"))
  
  table_ratings_agree <- agree_percentages_by_subgroup %>%
    gt(groupname_col = "category") %>%
    cols_label(question_label = "Use Case") %>%
    data_color(
      columns = -c(question_label),
      fn = function(x) {
        red_palette <- scales::col_numeric(
          palette = c("#D32F2F", "#FFCDD2"), 
          domain = c(0, 69.9))
        green_palette <- scales::col_numeric(
          palette = c("#C8E6C9", "#2E7D32"),  
          domain = c(70, 100))
        ifelse(x < 70, 
               red_palette(x),
               green_palette(x))})  %>%
    fmt_number(columns = -c(question_label), decimals = 1) %>%
    tab_options(table.font.size = 9, column_labels.font.size = 10, column_labels.background.color = "#E0E0E0", row_group.background.color = "#EEEEEE", table.width = 6) %>%
    tab_style(style = list(cell_fill(color = "#E0E0E0"), cell_text(weight = "bold")),
      locations = cells_column_labels()) %>%
    cols_align(align = "center", columns = -c(question_label)) %>%
    cols_width(question_label ~ px(120), everything() ~ px(90)) %>%
    opt_row_striping()
  
  table_ratings_agree

    
##list of text responses for disagreements
  origionalsurv <- origionalsurv %>%
    mutate(QID4 = gsub(",", ", ", QID4))
  
  clean_dis <- origionalsurv %>%
    select(QID4, QID30, QID31, QID33, QID34, QID35, QID36, QID37, QID38, QID39, QID40, QID41, QID43, QID44) %>%
    row_to_names(row_number = 1) %>%
    rename_with(~ str_remove(., "Please explain your disagreement with the use case for ") %>% 
                  str_remove('^"') %>% 
                  str_remove('"$'))
  
  new_column_names <- colnames(clean_dis)[-1]
  
  long_dis <- clean_dis %>%
    pivot_longer(
      cols = -1,  
      names_to = "Question",
      values_to = "Response") %>%
    filter(!is.na(Response)) %>%
    rename(Role = 1)
  
  disagreement_df <- long_dis %>%
    mutate(
      Response_With_Role = paste0(Response, " [", Role, "]"),
      Question = factor(Question, levels = new_column_names)) %>%
    group_by(Question) %>%
    summarize(
      Reasons_For_Disagreement = paste(Response_With_Role, collapse = "\n\n----------\n\n"))
  
#further comments on use cases
  overallcom <- origionalsurv %>%
    select(QID4, QID57) %>%
    row_to_names(row_number = 1) 
  
  long_comment <- overallcom %>%
    pivot_longer(
      cols = -1,  
      names_to = "Question",
      values_to = "Response") %>%
    filter(!is.na(Response)) %>%
    rename(Role = 1)
  
  overallcom_df <- long_comment %>%
    mutate(
      Response_With_Role = paste0(Response, " [", Role, "]")) %>%
    summarize(
      Overall_Comments = paste(Response_With_Role, collapse = "\n\n----------\n\n"))

###visualisations for prioritisation criteria
create_prioritisation_plot <- function(data, columns_wanted, agree_criteria, custom_labels) {
  response_levels = c("High importance", "Medium importance", "Low importance")
  response_counts <- data %>%
    pivot_longer(
      cols = columns_wanted,
      names_to = "question",
      values_to = "response") %>%
    filter(!is.na(response) & response != "Prefer not to respond") %>%
    mutate(response = factor(response, levels = response_levels)) %>%
    count(question,response)
  
  p <- ggplot(response_counts, aes(x = question, y = n, fill = response)) +
    geom_col(position = "dodge", width = 0.5) +
    scale_fill_viridis_d(option ="C")  + 
    labs(x = "Use Case", y = "Count", fill = "Response") +
    theme_minimal() +
    scale_x_discrete(labels = custom_labels) +
    theme(axis.text.x = element_text(hjust = 0.5, vjust = 0.5, size = 5),
          axis.text.y = element_text(size=6),
          legend.title = element_text(size = 7),  
          legend.text = element_text(size = 6),
          axis.title.x = element_text(size = 7),  
          axis.title.y = element_text(size = 7))
  
  return(p)
}

#infection priority
infectionpriority <- create_prioritisation_plot(
  data = qualsurv,
  columns_wanted = c("QID20_1", "QID20_2", "QID20_3"),
  agree_criteria = c("High importance", "Medium importance"),
  custom_labels = question_labels$infection_priority)

infectionpriority

#disease priority
diseasepriority <- create_prioritisation_plot(
  data = qualsurv,
  columns_wanted = c("QID20_4", "QID20_5", "QID20_6", "QID20_7", "QID20_8"),
  agree_criteria = c("High importance", "Medium importance"),
  custom_labels = question_labels$disease_priority)

diseasepriority

#treatment priority
treatmentpriority <- create_prioritisation_plot(
  data = qualsurv,
  columns_wanted = c("QID20_9", "QID20_10", "QID20_11"),
  agree_criteria = c("High importance", "Medium importance"),
  custom_labels = question_labels$treatment_priority)

treatmentpriority 

#posttreatment priority
posttreatmentpriority <- create_prioritisation_plot(
  data = qualsurv,
  columns_wanted = c("QID20_12", "QID20_13"),
  agree_criteria = c("High importance", "Medium importance"),
  custom_labels = question_labels$postTB_priority)

posttreatmentpriority

# Colour-coded table for stakeholder importance 
#Assigning the modal agreement response for each use cases/ stakeholder combination
ratings <- rolesepdf %>%
  filter(!is.na(Role)) %>%                
  group_by(Role) %>%                      
  summarize(across(starts_with("QID20_"), 
                   ~ {
                     values <- .[!is.na(.) & . != "Prefer not to respond"]
                     if(length(values) == 0) return(NA)
                     response_counts <- table(values)
                     max_count <- max(response_counts)
                     tied_responses <- names(response_counts[response_counts == max_count])
                     if(length(tied_responses) > 1) {
                       priority_order <- c("Low importance" = 1, 
                                           "Medium importance" = 2, 
                                           "High importance" = 3)
                       tied_responses <- tied_responses[order(priority_order[tied_responses])]
                       levels_only <- sub(" importance", "", tied_responses)
                       paste0(paste(levels_only, collapse = "-"), " importance")
                     } else {
                       tied_responses[1]}})) %>%
  mutate(across(starts_with("QID20_"), 
                ~ case_when(. == "Low-High importance" ~ "Medium importance", TRUE ~ .))) %>%
  mutate(across(starts_with("QID20_"), 
                ~ case_when(. == "Low-Medium-High importance" ~ "Medium importance", TRUE ~ .))) %>%
  mutate(across(starts_with("QID20_"),
                ~str_remove(.," importance$")))

#transposing so that stakeholders are columns and use cases are rows
transposed_ratings <- ratings %>%
  pivot_longer(
    cols = starts_with("QID20_"),
    names_to = "use_case",
    values_to = "importance") %>%
  pivot_wider(
    names_from = Role,
    values_from = importance) %>%
  mutate(use_case = all_question_labels[use_case])

#assigning an individual rank
individual_scores <- qualsurv %>%
  filter(!is.na(QID4)) %>%
  select(QID4, starts_with("QID20_")) %>%
  pivot_longer(
    cols = starts_with("QID20_"),
    names_to = "use_case_code",
    values_to = "importance") %>%
  filter(!is.na(importance), importance != "Prefer not to respond") %>%
  mutate(score = case_when(
    importance == "High importance" ~ 3,
    importance == "Medium importance" ~ 2,
    importance == "Low importance" ~ 1,
    TRUE ~ 0)) %>%
  mutate(use_case_code = all_question_labels[use_case_code])

individual_summary <- individual_scores %>%
  group_by(use_case_code) %>%
  summarize(
    Most_Selected_Importance = names(which.max(table(importance)))) %>%
  ungroup() 

#creating the final table
final_table_data <- transposed_ratings %>%
  left_join(individual_summary,by = c("use_case" = "use_case_code")) %>%
  left_join(use_case_categories, by = "use_case")

final_table_data <- final_table_data %>%
  mutate(Most_Selected_Importance = str_remove(Most_Selected_Importance, " importance$"))

table_ratings <- final_table_data %>%
  gt(groupname_col = "category") %>%
  cols_label(use_case = "Use Case", Most_Selected_Importance = "Overall") %>%
  cols_move_to_end(columns = c(Most_Selected_Importance)) %>%
  data_color(
    columns = -c(use_case),  
    colors = scales::col_factor(
      palette = c("darkgreen", "#F44336", "orange", "yellow", "lightgreen"),  
      domain = c("High", "Medium-High", "Medium", "Low-Medium", "Low"))) %>%
  tab_options(
    column_labels.background.color = "#E0E0E0",
    row_group.background.color = "#EEEEEE") %>%
  cols_align(
    align = "center",
    columns = -c(use_case)) %>%
  tab_style(
    style = list(
      cell_fill(color = "#E0E0E0"),
      cell_text(weight = "bold")),
    locations = cells_column_labels()) %>%
  cols_width(use_case ~ px(200), everything() ~ px(130)) %>%
  opt_row_striping()

table_ratings

#table showing just the ranking
# Calculate rankings per stakeholder group (Role)
stakeholder_rankings <- rolesepdf %>%
  select(Role, starts_with("QID20_")) %>%
  pivot_longer(
    cols = starts_with("QID20_"),
    names_to = "use_case_code",
    values_to = "importance") %>%
  filter(!is.na(importance), importance != "Prefer not to respond") %>%
  mutate(score = case_when(
    importance == "High importance" ~ 3,
    importance == "Medium importance" ~ 2,
    importance == "Low importance" ~ 1,
    importance == "Prefer not to respond" ~ NA,
    TRUE ~ 0)) %>%
  mutate(use_case = all_question_labels[use_case_code]) %>%
  group_by(Role, use_case) %>%
  summarize(
    Role_Total_Score = mean(score, na.rm = TRUE),
    .groups = "drop") %>%
  group_by(Role) %>%
  mutate(Role_Ranking = rank(-Role_Total_Score, ties.method = "min")) %>%
  select(Role, use_case, Role_Ranking)

# Pivot to get roles as columns
stakeholder_ranking_wide <- stakeholder_rankings %>%
  pivot_wider(
    names_from = Role,
    values_from = Role_Ranking)

importance_scores <- transposed_ratings %>%
  pivot_longer(
    cols = -use_case,
    names_to = "stakeholder",
    values_to = "importance") %>%
  mutate(score = case_when(
    importance == "High" ~ 3,
    importance == "Medium-High" ~ 2.5, 
    importance == "Medium" ~ 2,
    importance == "Low-Medium" ~ 1.5, 
    importance == "Low" ~ 1,
    TRUE ~ 0 )) %>%
  group_by(use_case) %>%
  summarize(Total_Score = sum(score, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(Ranking = rank(-Total_Score, ties.method = "min"))

# Join with the overall modal ranking (using the rankings already calculated)
new_table_data <- importance_scores %>%
  select(use_case, Ranking) %>%
  left_join(stakeholder_ranking_wide, by = "use_case") %>%
  left_join(use_case_categories, by = "use_case") %>%
  arrange(Ranking)

# Create the final table with gt
new_table <- new_table_data %>%
  gt() %>%
  cols_label(use_case = "Use Case", Ranking = "Overall Ranking", category = "Category") %>%
  cols_move_to_start(category) %>%
  data_color(
    columns = -c(use_case, category),  
    colors = scales::col_factor(
      palette = c("darkgreen", "lightgreen", "yellow", "orange", "#F44336"),
      domain = c(1:13))) %>%
  tab_options(
    column_labels.background.color = "#EEEEEE") %>%
  cols_align(
    align = "center",
    columns = -c(use_case)) %>%
  tab_style(
    style = list(
      cell_fill(color = "#EEEEEE"),
      cell_text(weight = "bold")),
    locations = cells_column_labels()) %>%
  cols_width(use_case ~ px(200), everything() ~ px(130)) %>%
  opt_row_striping()

new_table

#further comments on use case importance
overallcomimp <- origionalsurv %>%
  select(QID4, QID24) %>%
  row_to_names(row_number = 1) 

long_commentimp <- overallcomimp %>%
  pivot_longer(
    cols = -1,  
    names_to = "Question",
    values_to = "Response") %>%
  filter(!is.na(Response)) %>%
  rename(Role = 1)

overallcomimp_df <- long_commentimp %>%
  mutate(
    Response_With_Role = paste0(Response, " [", Role, "]")) %>%
  summarize(
    Overall_Comments = paste(Response_With_Role, collapse = "\n\n----------\n\n"))


#prioritisation criteria agreement plot
prioritisationcriteria <- create_agreement_plot(
  data = qualsurv,
  question_prefix = "QID27_",
  agree_criteria = c("Somewhat agree", "Strongly agree"),
  custom_labels = question_labels$prioritisation,
  x_axis = "Domain")

prioritisationcriteria

#Table for prioritisation
# Calculate overall agreement for prioritization criteria
priority_overall_agreement <- qualsurv %>%
  pivot_longer(
    cols = starts_with("QID27_"),
    names_to = "question",
    values_to = "response") %>%
  filter(!is.na(response)) %>%
  mutate(response = factor(response, levels = response_levels)) %>%
  group_by(question) %>%
  summarize(
    agree_count = sum(response %in% c("Somewhat agree", "Strongly agree"), na.rm = TRUE),
    total_responses = n(),
    percent_overall = round(agree_count / total_responses * 100, 1), .groups = "drop") %>%
  mutate(question_label = question_labels$prioritisation[question]) %>%
  select(question, question_label, percent_overall)

# Calculate agreement by role subgroup for prioritization criteria
priority_agree_by_subgroup <- rolesepdf %>%
  pivot_longer(
    cols = starts_with("QID27_"),
    names_to = "question",
    values_to = "response") %>%
  filter(!is.na(response)) %>%
  mutate(response = factor(response, levels = response_levels)) %>%
  group_by(Role, question) %>%
  summarize(
    agree_count = sum(response %in% c("Somewhat agree", "Strongly agree")),
    total_responses = n(),
    percent_agree = round(agree_count / total_responses * 100, 1), .groups = "drop") %>%
  mutate(question_label = question_labels$prioritisation[question]) %>%
  pivot_wider(
    id_cols = question_label,
    names_from = Role,
    values_from = percent_agree)

# Join with overall percentages
priority_table_data <- priority_agree_by_subgroup %>%
  left_join(
    select(priority_overall_agreement, question_label, Overall = percent_overall),
    by = "question_label")

# Create the table
priority_table <- priority_table_data %>%
  gt() %>%
  cols_label(question_label = "Prioritisation Criteria") %>%
  cols_move(columns = Overall, after = last_col()) %>%
  data_color(
    columns = -c(question_label),
    fn = function(x) {
      red_palette <- scales::col_numeric(
        palette = c("#D32F2F", "#FFCDD2"), 
        domain = c(0, 69.9))
      green_palette <- scales::col_numeric(
        palette = c("#C8E6C9", "#2E7D32"),  
        domain = c(70, 100))
      ifelse(x < 70, 
             red_palette(x),
             green_palette(x))})  %>%
  fmt_number(columns = -c(question_label), decimals = 1) %>%
  tab_options(table.font.size = 9, column_labels.font.size = 10, column_labels.background.color = "#EEEEEE", table.width = 6) %>%
  tab_style(style = list(cell_fill(color = "#EEEEEE"), cell_text(weight = "bold")),
            locations = cells_column_labels()) %>%
  cols_align(align = "center", columns = -c(question_label)) %>%
  cols_width(question_label ~ px(90), everything() ~ px(90)) %>%
  opt_row_striping()

priority_table

#reasons for disagreement with prioritisation criteria
prioritisedis <- origionalsurv %>%
  select(QID4, QID46, QID47, QID48, QID49, QID50) %>%
  row_to_names(row_number = 1) %>%
  rename_with(~ str_replace(., '^[^"]*"', "") %>% 
                str_remove('\\?$') %>%
                str_remove('"$'))

long_dispri <- prioritisedis %>%
  pivot_longer(
    cols = -1,  
    names_to = "Question",
    values_to = "Response") %>%
  filter(!is.na(Response)) %>%
  rename(Role = 1)

disagreementpri_df <- long_dispri %>%
  mutate(
    Response_With_Role = paste0(Response, " [", Role, "]")) %>%
  group_by(Question) %>%
  summarize(
    Reasons_For_Disagreement = paste(Response_With_Role, collapse = "\n\n----------\n\n"))


#further comments on prioritisation criteria
overallcompri <- origionalsurv %>%
  select(QID4, QID29) %>%
  row_to_names(row_number = 1) 

long_commentpri <- overallcompri %>%
  pivot_longer(
    cols = -1,  
    names_to = "Question",
    values_to = "Response") %>%
  filter(!is.na(Response)) %>%
  rename(Role = 1)

overallcompri_df <- long_commentpri %>%
  mutate(
    Response_With_Role = paste0(Response, " [", Role, "]")) %>%
  summarize(
    Overall_Comments = paste(Response_With_Role, collapse = "\n\n----------\n\n"))

