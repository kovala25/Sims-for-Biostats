library(tidyverse)
library(openxlsx)

setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
getwd()

p_set1 = c(.01, .03)
p_set2 = c(.01, .03, .001)

dat1 = data.frame(cbind(p_raw = p_set1,
                        p_adjusted = p.adjust(p_set1, method = "BH")))
dat2 = data.frame(cbind(p_raw = p_set2,
                        p_adjusted = p.adjust(p_set2, method = "BH")))


p.adjust(p_set1, method = "BH")
p.adjust(p_set2, method = "BH")


#############################
## Batch effects
#############################

# This part of the code can be used if you want to save results at the end for different..
# ... scenarios.
## If making a new worksheet
# wb <- createWorkbook("Testing Batch effects.xlsx")
## If calling an old one
# wb <- loadWorkbook("Testing Batch effects.xlsx")


### Columns show: balanced treatment assignment to batches (and batch corrected)...
### ... unbalanced (and batch corrected), then the same two without batch corrections
sims = 1000

Batch_testing_results = as.data.frame(matrix(NA,
                                             ncol = 4, 
                                             nrow = sims))
colnames(Batch_testing_results) = c("balanced_no_batch_correction",
                                    "balanced_batch_corrected",
                                    "unbalanced_no_batch_correction",
                                    "unbalanced_batch_corrected")


## What is the global mean?
b0 = 3

## How many batches were run?
num_batches = 2
## The number of samples per batch
samples_per_batch = c(50, 50)
## The treatment and placebo splits (assuming equal size)
group_sizes = samples_per_batch/2
## Batch labels to be used to make a factor variable.
Batches = paste0("Batch ", 1:num_batches)

## Make the group variable assignment.
batch_labels = c(rep(Batches[1], samples_per_batch[1]),
                 rep(Batches[2], samples_per_batch[2]))

### NOTE: Could make this a distribution??
### NOTE: Could make this a distribution??
## True treatment effect size.
Treatment_effect = 0

## Batch noise variable for each batch:
batch1_noise = b0*.5
batch2_noise = b0*.5

set.seed(123)

a = 0.8
b = 0.2

for(sim in 1:sims){
  
  ##############################################################################
  ### Pre-step: These parts are the same within a given simulation for both...
  ### ... the balanced and unbalanced cases:
  ##############################################################################
  
  ## Change in mean (intercept) per batch.
  # batch_effects = rnorm(num_batches, mean = 4, sd = 6)
  batch_effects = c(-1, 10)
  
  
  ##############################################################################
  ### Part 1: balanced treatment assignments between batches:
  ##############################################################################
  
  
  
  ### This is so batch and treatment don't perfectly partition (good!!).
  treatment_labels = c(rep("Treatment", a*samples_per_batch[1]), 
                       rep("Placebo", b*samples_per_batch[1]),
                       rep("Treatment", b*samples_per_batch[2]), 
                       rep("Placebo", a*samples_per_batch[2]))
  # treatment_labels = c(rep("Treatment", .5*samples_per_batch[1]), 
  #                      rep("Placebo", .5*samples_per_batch[1]),
  #                      rep("Treatment", .5*samples_per_batch[2]), 
  #                      rep("Placebo", .5*samples_per_batch[2]))
  
  data = data.frame(cbind(batch_labels = batch_labels,
                          treatment_labels = treatment_labels))
  
  # Treated and placebos evenly mixed across the two batches.
  table(data$batch_labels, data$treatment_labels)
  
  
  ## The true observed responses without measurement noise. Technically...
  ## ... the batch effect is a kind of measurement noise?
  true_response = b0 + 
    # Adding treatment effect for treated patients
    ifelse(treatment_labels=="Treatment", Treatment_effect, 0) +
    # Adding batch effects to patients.
    ifelse(batch_labels==Batches[1], batch_effects[1], batch_effects[2])
  ## Adding general noise (same across both batches)
  # observed_response = true_response +
  #   rnorm(sum(samples_per_batch), mean = 0, sd = 1)
  ### batches have their own noise distribution
  observed_response = true_response +
    ifelse(batch_labels==Batches[1], rnorm(sum(batch_labels==Batches[1]), mean = 0, sd = batch1_noise),
           rnorm(sum(batch_labels==Batches[2]), mean = 0, sd = batch2_noise))
  
  
  ## Make some plots here to show what batch effects can do!
  if(sim ==1){
    
    plot_data = data.frame(observed_response = observed_response,
                           treatment_labels = treatment_labels,
                           batch_labels = batch_labels)
    
    # Making a variable that finds each person's batch and treatment combination label.
    plot_data = plot_data %>%
      mutate(all_combinations = case_when(
        treatment_labels=="Treatment" & batch_labels=="Batch 1" ~ "B1_Treated",
        treatment_labels=="Placebo" & batch_labels=="Batch 1" ~ "B1_Placebo",
        treatment_labels=="Treatment" & batch_labels=="Batch 2" ~ "B2_Treated",
        treatment_labels=="Placebo" & batch_labels=="Batch 2" ~ "B2_Placebo",
        TRUE ~ NA_character_
        
      ))
    
    hist_by_group_color_treatment_groups_well_mixed = plot_data %>%
      ggplot(aes(x = observed_response, col = treatment_labels, fill = treatment_labels))+
      geom_histogram(alpha = 0.6, position = "identity") +
      scale_fill_manual(values = c("Treatment" = "#1f78b4", "Placebo" = "#e6550d")) +
      scale_color_manual(values = c("Treatment" = "#1f78b4", "Placebo" = "#e6550d")) +
      theme_bw()+
      labs(x = "Measure of molecular feature",
           fill = "Treatment label",
           col = "Treatment label")
    
    print(hist_by_group_color_treatment_groups_well_mixed)
    
    hist_by_batch_color_treatment_groups_well_mixed = plot_data %>%
      ggplot(aes(x = observed_response, col = batch_labels, fill = batch_labels))+
      geom_histogram(alpha = 0.6, position = "identity") +
      scale_fill_manual(values = c("Batch 1" = "#636363", "Batch 2" = "#bdbdbd")) +  # Greyscale for batches
      scale_color_manual(values = c("Batch 1" = "#636363", "Batch 2" = "#bdbdbd")) +
      theme_bw()+
      labs(x = "Measure of molecular feature",
           fill = "Batch label",
           col = "Batch label")
    
    print(hist_by_batch_color_treatment_groups_well_mixed)
    
    hist_by_combination_color_treatment_groups_well_mixed = plot_data %>%
      ggplot(aes(x = observed_response, col = all_combinations, fill = all_combinations))+
      geom_histogram(alpha = 0.6, position = "identity") +
      scale_fill_manual(values = c(
        "B1_Treated"  = "#1f78b4",   # Dark blue
        "B2_Treated"  = "#a6cee3",   # Light blue
        "B1_Placebo"  = "#e6550d",   # Dark orange
        "B2_Placebo"  = "#fdbb84"    # Light orange
      )) +
      scale_color_manual(values = c(
        "B1_Treated"  = "#1f78b4",
        "B2_Treated"  = "#a6cee3",
        "B1_Placebo"  = "#e6550d",
        "B2_Placebo"  = "#fdbb84"
      )) +
      theme_bw()+
      labs(x = "Measure of molecular feature",
           fill = "All combinations",
           col = "All combinations")
    
    print(hist_by_combination_color_treatment_groups_well_mixed)
    
    panel_of_plots_when_treatment_groups_well_mixed = ggpubr::ggarrange(hist_by_group_color_treatment_groups_well_mixed,
                                                                        hist_by_batch_color_treatment_groups_well_mixed,
                                                                        hist_by_combination_color_treatment_groups_well_mixed)
    
    print(panel_of_plots_when_treatment_groups_well_mixed)
    
  }
  
  balanced_ignore_batching_model = lm(observed_response ~ treatment_labels)
  summary(balanced_ignore_batching_model)
  balanced_accounting_for_batches_model = lm(observed_response ~ treatment_labels + batch_labels)
  summary(balanced_accounting_for_batches_model)
  
  ## Record p-values for the treatment variables:
  Batch_testing_results[sim,"balanced_no_batch_correction"] = coef(summary(balanced_ignore_batching_model))["treatment_labelsTreatment", "Pr(>|t|)"]
  Batch_testing_results[sim,"balanced_batch_corrected"] = coef(summary(balanced_accounting_for_batches_model))["treatment_labelsTreatment", "Pr(>|t|)"]
  
  ###############################################################################
  #### Second part is with treatment and placebos with no overlap in batches.
  ###############################################################################
  
  ### This will put treatment and placebos in their own batches (bad!!)
  treatment_labels = c(rep("Treatment", 1*samples_per_batch[1]), 
                       rep("Placebo", 0*samples_per_batch[1]),
                       rep("Treatment", 0*samples_per_batch[2]), 
                       rep("Placebo", 1*samples_per_batch[2]))
  
  data = data.frame(cbind(batch_labels = batch_labels,
                          treatment_labels = treatment_labels))
  
  # Treated and placebos evenly mixed across the two batches.
  table(data$batch_labels, data$treatment_labels)
  
  
  ## The true observed responses without measurement noise. Technically...
  ## ... the batch effect is a kind of measurement noise?
  true_response = b0 + 
    # Adding treatment effect for treated patients
    ifelse(treatment_labels=="Treatment", Treatment_effect, 0) +
    # Adding batch effects to patients.
    ifelse(batch_labels==Batches[1], batch_effects[1], batch_effects[2])
  ## Adding general noise (same across both batches)
  # observed_response = true_response +
  #   rnorm(sum(samples_per_batch), mean = 0, sd = 1)
  ### batches have their own noise distribution
  observed_response = true_response +
    ifelse(batch_labels==Batches[1], rnorm(sum(batch_labels==Batches[1]), mean = 0, sd = batch1_noise),
           rnorm(sum(batch_labels==Batches[2]), mean = 0, sd = batch2_noise))
  
  
  ## Make some plots here to show what batch effects can do!
  if(sim ==1){
    
    plot_data = data.frame(observed_response = observed_response,
                           treatment_labels = treatment_labels,
                           batch_labels = batch_labels)
    
    # Making a variable that finds each person's batch and treatment combination label.
    plot_data = plot_data %>%
      mutate(all_combinations = case_when(
        treatment_labels=="Treatment" & batch_labels=="Batch 1" ~ "B1_Treated",
        treatment_labels=="Placebo" & batch_labels=="Batch 1" ~ "B1_Placebo",
        treatment_labels=="Treatment" & batch_labels=="Batch 2" ~ "B2_Treated",
        treatment_labels=="Placebo" & batch_labels=="Batch 2" ~ "B2_Placebo",
        TRUE ~ NA_character_
        
      ))
    
    hist_by_group_color_treatment_groups_not_mixed = plot_data %>%
      ggplot(aes(x = observed_response, col = treatment_labels, fill = treatment_labels))+
      geom_histogram(alpha = 0.8)+
      scale_fill_manual(values = c("steelblue", "orange")) +
      scale_color_manual(values = c("steelblue", "orange")) +
      theme_bw()+
      labs(x = "Measure of molecular feature",
           col = "Treatment label",
           fill = "Treatment label")
    
    print(hist_by_group_color_treatment_groups_not_mixed)
    
    hist_by_batch_color_treatment_groups_not_mixed = plot_data %>%
      ggplot(aes(x = observed_response, col = batch_labels, fill = batch_labels))+
      geom_histogram(alpha = 0.8)+
      scale_fill_manual(values = c( "orange", "steelblue")) +
      scale_color_manual(values = c( "orange", "steelblue")) +
      theme_bw()+
      labs(x = "Measure of molecular feature",
           col = "Batch label",
           fill = "Batch label")
    
    print(hist_by_batch_color_treatment_groups_not_mixed)
    
    hist_by_combination_color_treatment_groups_not_mixed = plot_data %>%
      ggplot(aes(x = observed_response, col = all_combinations, fill = all_combinations))+
      geom_histogram(alpha = 0.8)+
      scale_fill_manual(values = c( "orange", "steelblue")) +
      scale_color_manual(values = c( "orange", "steelblue")) +
      theme_bw()+
      labs(x = "Measure of molecular feature",
           col = "All combinations",
           fill = "All combinations")
    
    print(hist_by_combination_color_treatment_groups_not_mixed)
    
    panel_of_plots_when_treatment_groups_well_mixed = ggpubr::ggarrange(hist_by_group_color_treatment_groups_not_mixed,
                                                                        hist_by_batch_color_treatment_groups_not_mixed,
                                                                        hist_by_combination_color_treatment_groups_not_mixed)
    
    print(panel_of_plots_when_treatment_groups_well_mixed)
    
  }
  
  unbalanced_ignore_batching_model = lm(observed_response ~ treatment_labels)
  summary(unbalanced_ignore_batching_model)
  unbalanced_accounting_for_batches_model = lm(observed_response ~ treatment_labels + batch_labels)
  # unbalanced_accounting_for_batches_model = lm(observed_response ~ batch_labels + treatment_labels)
  summary(unbalanced_accounting_for_batches_model)
  
  ## Record p-values for the treatment variables:
  Batch_testing_results[sim,"unbalanced_no_batch_correction"] = coef(summary(unbalanced_ignore_batching_model))["treatment_labelsTreatment", "Pr(>|t|)"]
  Batch_testing_results[sim,"unbalanced_batch_corrected"] = coef(summary(unbalanced_accounting_for_batches_model))["treatment_labelsTreatment", "Pr(>|t|)"]
  
  
  
}

long_batch_testing_results = Batch_testing_results %>%
  pivot_longer(cols = everything(), names_to = "Scenario", values_to = "Treatment_p_value")

results =  long_batch_testing_results %>%
  group_by(Scenario) %>%
  summarise(fraction_stat_sig = sum(Treatment_p_value < .05)/n())

# Add a new sheet
# addWorksheet(wb, sheetName = paste0("Tr bal batch_sd low B TR ", as.character(Treatment_effect)))

# Write the data to the new sheet
# writeData(wb, sheet = paste0("Tr bal batch_sd low B TR ", as.character(Treatment_effect)), x = results)


############################################
## Only at the end!
#############################################

# Save the workbook (overwrite the original file)
# saveWorkbook(wb, file = "Testing Batch effects.xlsx", overwrite = TRUE)




#####################################
## 6.) Trouble detecting signal when placebos and treated in different batches.
#####################################