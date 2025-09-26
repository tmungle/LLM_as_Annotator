library(tidyverse)
library(caret)
library(pROC)
library(irr)
library(kableExtra)
library(tableone)
library(caret)
library(boot)
library(epiR)

rm(list = ls())
set.seed(06052025)

center = "SU"
phenotye = "Glaucoma" #"Diabetic Retinopathy" #"Age-related Macular Degeneration"  #      
phe <- "GLA"#   "DR" # "DR" # 
icd =  "GLA_icd_bfr" # "DR_ICD_bfr" # "amdicd_bfr" #  

final_grade <- paste0(phe, "_DEPT_GRADE")
grader1_var <- paste0(phe, "_GR1")
grader2_var <- paste0(phe, "_GR2")

fig_dir <- ""
table_dir <- ""

### Please provide the path to the predictions 
### column names
# COlumns-  GLA_icd_bfr	UNIQUE_SOURCE_ID	GLA_GR1	GLA_GR2	GLA_GR3	GLA_DEPT_GRADE	biomistral_InstructionBased	biomistral_NULL	biomistral_Prefix	gemma2_InstructionBased	gemma2_NULL	gemma2_Prefix	llama3_InstructionBased	llama3_NULL	llama3_Prefix	llama31_InstructionBased	llama31_NULL	llama31_Prefix	med42_InstructionBased	med42_NULL	med42_Prefix	mistral_InstructionBased	mistral_NULL	mistral_Prefix	qwen_InstructionBased	qwen_NULL	qwen_Prefix	yi_InstructionBased	yi_NULL	yi_Prefix
# GLA_icd_bfr - icd code
# GLA_GR1	GLA_GR2	GLA_GR3	- individual grader rating
# GLA_DEPT_GRADE - column created by merging above 3 graders rating
# rest of the columns are LLM prediction

predictions_1k_ <- read.csv(paste0("/Raw results/", center, "_Consolidated_results_", phe, ".csv"))

columns_to_select <- c("qwen_InstructionBased", "mistral_InstructionBased", "llama3_InstructionBased", "gemma2_InstructionBased", "med42_InstructionBased" )

predictions_1k <- predictions_1k_ %>% 
  # select(-ends_with("NULL"), -ends_with("Prefix"), -starts_with("yi"), -starts_with("llama31"), -starts_with("bio"), -contains("icd"))
  select(-ends_with("NULL"), -ends_with("Prefix"), -starts_with("yi"), -starts_with("llama31"), -starts_with("bio"))

predictions_1k <- predictions_1k %>% 
  mutate(GS = ifelse(!!sym(final_grade) == "DEFINITE", 1, 0)) %>%
  mutate(GS1 = ifelse(!!sym(grader1_var) == "DEFINITE", 1, 0)) %>%
  mutate(GS2 = ifelse(!!sym(grader2_var) == "DEFINITE", 1, 0)) %>% 
  rename(Qwen = qwen_InstructionBased,
         Mistral = mistral_InstructionBased,
         Med42 = med42_InstructionBased,
         Llama3 = llama3_InstructionBased,
         Gemma2 = gemma2_InstructionBased)

# check for NA
table(predictions_1k$GS, useNA = "ifany")

annotators = c("GS1", "GS2", icd, "Qwen", "Mistral", "Med42", "Llama3", "Gemma2" )
display_names = c("Grader 1", "Grader 2", "ICD" , "Qwen", "Mistral", "Med42", "Llama3", "Gemma2")

dev_data <- predictions_1k


##### Calculate agreement of positives and negatives #####

condition_vector <- c(paste0("No ", phenotye), phenotye)

calculate_agreement <- function(data, n) {
  # data = dev_data
  # n = 4
  # Initialize an empty data frame to store results
  results <- data.frame(Grader = character(), Group = character(),
                        Count_Agreed = integer(), Total = integer(),
                        Proportion_Agreement = numeric(), stringsAsFactors = FALSE)
  
  
  # Loop through each grader (GR1, GR2)
  for (grader in c("GS1", "GS2")) {
    no_condition_data <- data %>%
      filter(rowSums(select(., "Qwen", "Mistral", "Med42", "Llama3", "Gemma2") == 0) >= n)
    
    count_no_condition_agreed <- sum(no_condition_data[[grader]] == 0, na.rm = TRUE)
    total_no_condition <- nrow(no_condition_data)
    proportion_no_condition <- ifelse(total_no_condition > 0, count_no_condition_agreed / total_no_condition, NA)
    
    # Calculate agreement for the specified condition (1)
    condition_data <- data %>%
      filter(rowSums(select(., "Qwen", "Mistral", "Med42", "Llama3", "Gemma2") == 1) >= n)
    
    count_condition_agreed <- sum(condition_data[[grader]] == 1, na.rm = TRUE)
    total_condition <- nrow(condition_data)
    proportion_condition <- ifelse(total_condition > 0, count_condition_agreed / total_condition, NA)
    
    # Append results to the data frame
    results <- rbind(results,
                     data.frame(Grader = ifelse(grader =="GS1", "Grader 1", "Grader 2"),
                                Group = factor(paste0("No ", phenotye), levels = condition_vector),
                                Count_Agreed = count_no_condition_agreed,
                                Total = total_no_condition,
                                Proportion_Agreement = proportion_no_condition),
                     data.frame(Grader = ifelse(grader =="GS1", "Grader 1", "Grader 2"),
                                Group = factor(phenotye, levels = condition_vector),
                                Count_Agreed = count_condition_agreed,
                                Total = total_condition,
                                Proportion_Agreement = proportion_condition))
  }
  
  return(results)
}



number_of_llms_agree_values <- c(3, 4, 5)
consolidated_results <- data.frame()

for (number_of_llms_agree in number_of_llms_agree_values) {
  
  agreement_results <- calculate_agreement(dev_data, number_of_llms_agree)
  agreement_results$Number_of_LLMs_Agree <- number_of_llms_agree
  
  consolidated_results <- rbind(consolidated_results, agreement_results)
}

write.csv(consolidated_results, file = paste0(table_dir, center, "_", phenotye, "_agreement_results.csv"), row.names = FALSE)


##### Human Efforts #####

total_samples <- nrow(dev_data)

# Initialize a data frame to store results
human_effort_cases <- data.frame(Number_of_LLMs_Agree = integer(),
                                 Total_Not_Selected = integer(),
                                 Total_Sample_Size = integer(),
                                 Proportion_Not_Selected = numeric(),
                                 stringsAsFactors = FALSE)

# Loop through each Number_of_LLMs_Agree
for (number_of_llms_agree in number_of_llms_agree_values) {
  
  # Filter cases based on Number_of_LLMs_Agree and Grader
  selected_cases <- consolidated_results %>%
    filter(Number_of_LLMs_Agree == number_of_llms_agree, Grader == "Grader 1")
  
  # Count the total agreed cases
  total_agreed_cases <- sum(selected_cases$Total, na.rm = TRUE)
  
  # Calculate the number of cases requiring human effort
  total_not_selected <- total_samples - total_agreed_cases
  
  # Calculate the proportion of cases requiring human effort
  proportion_not_selected <- total_not_selected / total_samples
  
  # Append results to the data frame
  human_effort_cases <- rbind(human_effort_cases, 
                              data.frame(Number_of_LLMs_Agree = number_of_llms_agree,
                                         Total_Not_Selected = total_not_selected,
                                         Total_Sample_Size = total_samples,
                                         Proportion_Not_Selected = proportion_not_selected * 100))
}

write.csv(human_effort_cases, file = paste0(table_dir, center, "_", phenotye, "_human_effort_cases.csv"), row.names = FALSE)


##### New columns - N LLMs agree #####
create_agreement_columns <- function(data, n_values, fallback_column) {
  
  gs_usage_counts <- numeric(length(n_values))
  names(gs_usage_counts) <- n_values
  
  for (i in seq_along(n_values)) {
    n <- n_values[i]
    
    new_column_name <- paste0("LLM_Agree_", n, "_", fallback_column)
    
    data[[new_column_name]] <- ifelse(
      rowSums(data[, c("Qwen", "Mistral", "Med42", "Llama3", "Gemma2")] == 1, na.rm = TRUE) >= n,
      1,  
      ifelse(
        rowSums(data[, c("Qwen", "Mistral", "Med42", "Llama3", "Gemma2")] == 0, na.rm = TRUE) >= n,
        0,  
        data[[fallback_column]]  
      )
    )
    
    gs_usage_counts[i] <- nrow(data) - sum(
      rowSums(data[, c("Qwen", "Mistral", "Med42", "Llama3", "Gemma2")] == 1, na.rm = TRUE) >= n, 
      rowSums(data[, c("Qwen", "Mistral", "Med42", "Llama3", "Gemma2")] == 0, na.rm = TRUE) >= n
    )
  }
  
  for (i in seq_along(n_values)) {
    cat(fallback_column, "was used", gs_usage_counts[i], "times for n =", n_values[i], "\n")
  }
  
  return(data)
}

n_values <- c(3, 4, 5)
dev_data <- create_agreement_columns(dev_data, n_values, "GS1")
dev_data <- create_agreement_columns(dev_data, n_values, "GS2")
# dev_data <- create_agreement_columns(dev_data, n_values, icd)

##### Kappa for new columns ##### 

calculate_kappa <- function(data, annotators, display_names) {
  # Initialize Kappa results data frame
  kappa_results <- data.frame(
    annotator1 = character(),
    annotator2 = character(),
    kappa = numeric(),
    stringsAsFactors = FALSE
  )
  
  # Calculate Kappa scores
  for (i in 1:length(annotators)) {
    for (j in 1:length(annotators)) {
      if (i == j) {
        kappa_val <- 1.0
      } else {
        col1 <- annotators[i]
        col2 <- annotators[j]
        
        # Store rows where both the columns have entry. Exclude NA, NaN etc.
        valid_rows <- complete.cases(data[, c(col1, col2)])
        if (sum(valid_rows) > 10) {
          kappa_val <- kappa2(cbind(data[[col1]][valid_rows], data[[col2]][valid_rows]))$value
        } else {
          kappa_val <- NA
        }
      }
      
      kappa_results <- rbind(
        kappa_results,
        data.frame(
          annotator1 = display_names[i],
          annotator2 = display_names[j],
          kappa = kappa_val,
          stringsAsFactors = FALSE
        )
      )
    }
  }
  
  return(kappa_results)
}


create_kappa_heatmap <- function(kappa_results, display_names, base_label, fall_back, phenotye, fig_dir, center) {
  # kappa_results = kappa_results_new
  # display_names = display_names_new
  # base_label = "Grader 2"
  # fall_back = "Grader 1"
  # Filter results for the heatmap
  kappa_results_filtered <- kappa_results %>%
    mutate(annotator1 = factor(annotator1, levels = rev(display_names)),
           annotator2 = factor(annotator2, levels = display_names)) %>% 
    filter(annotator2 == base_label) 
  
  kappa_results_unique <- kappa_results_filtered %>%
    filter(!(annotator1 == base_label))
  
  # Create the heatmap
  irr_plot <- ggplot(kappa_results_unique, aes(x = annotator2, y = annotator1, fill = kappa)) +
  # ggplot(kappa_results_unique, aes(x = annotator2, y = annotator1, fill = kappa)) +
    geom_tile() +
    geom_text(aes(label = sprintf("%.2f", kappa),
                  color = ifelse(kappa > 0.6, "black", "white")),
              size = 5) +
    scale_fill_viridis_c(
      option = "magma", 
      limits = c(0, 1)
    ) +
    scale_color_identity() +
    scale_x_discrete(labels = str_wrap(display_names, width = 15)) +
    labs(title = "Inter-Annotator Agreement\n(Cohen's Kappa)",
         subtitle = phenotye,
         x = "Annotators", y = "Annotators",
         caption = "Kappa Interpretation: <0 Poor, 0.01-0.20 Slight, 0.21-0.40 Fair, 0.41-0.60 Moderate, 0.61-0.80 Substantial, 0.81-1.00 Almost Perfect") +
    theme_classic() +
    theme(
      panel.grid = element_blank(),
      axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 5), size = 14),
      axis.text.y = element_text(margin = margin(r = 5), size = 14),
      axis.title.x = element_text(size = 14, face = "bold"),
      axis.title.y = element_text(size = 14, face = "bold"),
      axis.line = element_blank(),
      axis.ticks = element_blank(),
      plot.title = element_text(size = 15, face = "bold"),
      legend.text = element_text(size = 12),
      legend.title = element_text(size = 14),
      strip.text.x = element_text(size = 15, face = "bold")
    )
  
  # Save the plot
  ggsave(file.path(fig_dir, paste0(center, "_", phenotye, "_IRR_LLMs_", base_label, "_vs_fall_back_", fall_back, ".tiff")),
         plot = irr_plot,
         width = 5, height = 8, dpi = 300,
         device = "tiff", compression = "lzw")

  return(kappa_results_filtered)
}

### GS1 was used to diagreement
# annotators_new <- c("GS2", "GS1", icd, "Qwen", "Mistral", "Med42", "Llama3", "Gemma2", paste0("LLM_Agree_", n_values, "_GS1"))
# display_names_new <- c("Grader 2", "Grader 1", "ICD", "Qwen", "Mistral", "Med42", "Llama3", "Gemma2", paste0(n_values, " LLMs Agree"))

annotators_new <- c("GS2", "GS1", icd, paste0("LLM_Agree_", n_values, "_GS1"))
display_names_new <- c("Grader 2", "Grader 1", "ICD", paste0(n_values, " LLMs Agree"))

kappa_results_new <- calculate_kappa(dev_data, annotators_new, display_names_new)
# create_kappa_heatmap(kappa_results_new, display_names_new, "Grader 2",  "Grader 1", phenotye, fig_dir, center)
kappa_results_filtered_G2_vs_fbG1 <- create_kappa_heatmap(kappa_results_new, display_names_new, "Grader 2",  fall_back = "Grader 1", phenotye, fig_dir, center)

### GS2 was used to diagreement
# annotators_new <- c("GS1", "GS2", icd, "Qwen", "Mistral", "Med42", "Llama3", "Gemma2", paste0("LLM_Agree_", n_values, "_GS2"))
# display_names_new <- c("Grader 1", "Grader 2", "ICD", "Qwen", "Mistral", "Med42", "Llama3", "Gemma2", paste0(n_values, " LLMs Agree"))

annotators_new <- c("GS1", "GS2", icd, paste0("LLM_Agree_", n_values, "_GS2"))
display_names_new <- c("Grader 1", "Grader 2", "ICD", paste0(n_values, " LLMs Agree"))

kappa_results_new <- calculate_kappa(dev_data, annotators_new, display_names_new)
kappa_results_filtered_G1_vs_fbG2 <- create_kappa_heatmap(kappa_results_new, display_names_new, "Grader 1", fall_back = "Grader 2", phenotye, fig_dir, center)

### Get average value

filtered_G1_vs_fbG2 <- kappa_results_filtered_G1_vs_fbG2 %>%
  filter(!(annotator1 %in% c("Grader 1", "Grader 2")))

filtered_G2_vs_fbG1 <- kappa_results_filtered_G2_vs_fbG1 %>%
  filter(!(annotator1 %in% c("Grader 1", "Grader 2")))

# Step 1: Combine the results
combined_results <- filtered_G1_vs_fbG2 %>%
  rename(kappa_G1 = kappa) %>%
  left_join(filtered_G2_vs_fbG1 %>% rename(kappa_G2 = kappa), 
            by = c("annotator1"))

# Step 2: Calculate the average Kappa
combined_results <- combined_results %>%
  mutate(average_kappa = rowMeans(select(., starts_with("kappa")), na.rm = TRUE))


irr_combined_results <- ggplot(combined_results, aes(x = " ", y = annotator1, fill = average_kappa)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.2f", average_kappa),
                color = ifelse(average_kappa > 0.6, "black", "white")),
            size = 5) +
  scale_fill_viridis_c(
    option = "magma", 
    limits = c(0, 1),
    name = "Average\nKappa Score\n"
  ) +
  scale_color_identity() +
  scale_x_discrete(labels = str_wrap(display_names, width = 15)) +
  labs(title = "Inter-Annotator Agreement\n(Cohen's Kappa)",
       subtitle = phenotye,
       x = NULL, y = "Annotators",
       caption = "Kappa Interpretation: <0 Poor, 0.01-0.20 Slight, 0.21-0.40 Fair, 0.41-0.60 Moderate, 0.61-0.80 Substantial, 0.81-1.00 Almost Perfect") +
  theme_classic() +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1, margin = margin(t = 5), size = 14),
    axis.text.y = element_text(margin = margin(r = 5), size = 14),
    axis.title.x = element_text(size = 14, face = "bold"),
    axis.title.y = element_text(size = 14, face = "bold"),
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    plot.title = element_text(size = 15, face = "bold"),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 14),
    strip.text.x = element_text(size = 15, face = "bold")
  )

ggsave(file.path(fig_dir, paste0(center, "_", phenotye, "_IRR_combined_results.tiff")),
       plot = irr_combined_results,
       width = 5, height = 8, dpi = 300,
       device = "tiff", compression = "lzw")

write.csv(combined_results, file = paste0(table_dir, center, "_", phenotye, "_IRR_combined_results.csv"), row.names = FALSE)


######
# RUN BELOW WHEN YOU HAVE RESULTS FOR ALL THE OCULAR CONDITIONS
# YOU WILL REQUIRE 3 FILES (GLA, DR and AMD) - from "Calculate agreement of positives and negatives" section (above)
######

amd_data <- read_csv(paste0(table_dir, "SU_Age-related macular Degeneration_agreement_results.csv"))
dr_data <- read_csv(paste0(table_dir, "SU_Diabetic Retinopathy_agreement_results.csv"))
glaucoma_data <- read_csv(paste0(table_dir, "SU_Glaucoma_agreement_results.csv"))

amd_data <- amd_data %>% mutate(Condition = "Age-related Macular Degeneration")
dr_data <- dr_data %>% mutate(Condition = "Diabetic Retinopathy")
glaucoma_data <- glaucoma_data %>% mutate(Condition = "Glaucoma")

combined_data <- bind_rows(amd_data, dr_data, glaucoma_data)
combined_data$Condition <- factor(combined_data$Condition, 
                                  levels = c("Glaucoma", "Diabetic Retinopathy", "Age-related Macular Degeneration"))

combined_data <- combined_data %>%
  mutate(Group = ifelse(grepl("No", Group), "Not Present", "Present"))

calculate_se <- function(successes, trials) {
  if (trials == 0) return(NA)  # Avoid division by zero
  test_result <- binom.test(successes, trials)
  se <- (test_result$conf.int[2] - test_result$conf.int[1]) / (2 * qnorm(0.975))  # Calculate SE from CI
  return(se)
}

combined_data <- combined_data %>%
  rowwise() %>%
  mutate(Standard_Error = calculate_se(Count_Agreed, Total)) %>%
  ungroup()


color_palette <- c(
  "Present.3" = "#A4D7E1",
  "Not Present.3" = "#FFB2A6",
  "Present.4" = "#A4D7E1",
  "Not Present.4" = "#FFB2A6",
  "Present.5" = "#A4D7E1",
  "Not Present.5" = "#FFB2A6"
)


agreement_plt <- ggplot(combined_data, aes(x = Grader, y = Proportion_Agreement, fill = interaction(Group, Number_of_LLMs_Agree))) +
  # ggplot(combined_data, aes(x = Grader, y = Proportion_Agreement, fill = interaction(Group, Number_of_LLMs_Agree))) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9), width = 0.7) +  # Adjust width for spacing
  geom_errorbar(aes(ymin = Proportion_Agreement - Standard_Error, 
                    ymax = Proportion_Agreement + Standard_Error),
                position = position_dodge(width = 0.9), width = 0.25, color = "#696969") +
  # geom_text(aes(label = scales::percent(Proportion_Agreement, accuracy = 0.01)), 
  #           position = position_dodge(0.9), vjust = 0.5, hjust = 0.5, angle = 45, size = 3.5) +
  labs(title = "Proportion of Human Agreement by Grader, Group, and Number of LLMs Agreeing for Each Condition",
       y = "Proportion of Agreement",
       x = "Grader") +
  scale_fill_manual(name = "Group and Number of LLMs Agreeing", values = color_palette) +  
  scale_y_continuous(labels = scales::percent) +
  facet_wrap(~ Condition) +  # Create separate panels for each Condition
  theme_classic() +
  theme(
    panel.grid = element_blank(),
    strip.background = element_blank(),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(margin = margin(r = 5), size = 14),
    axis.title.x = element_text(size = 14, face = "bold"),
    axis.title.y = element_text(size = 14, face = "bold"),
    # axis.line = element_blank(),
    # axis.ticks = element_blank(),
    plot.title = element_text(size = 15, face = "bold"),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 14),
    strip.text.x = element_text(size = 15, face = "bold")
  )

ggsave(file.path(fig_dir, paste0("Combined_agreement.tiff")),
       plot = agreement_plt,
       width = 14, height = 6, dpi = 300,
       device = "tiff", compression = "lzw")





