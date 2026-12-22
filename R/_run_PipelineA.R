# This script runs all of the Rmd and R scripts in the 'PipelineA' series.

# Please note that 'PipelineA' is merely an organizational label - Brandon 
# and I were getting lost in the myriad and unorganized scripts in this 
# R project, so we put them in an organized workflow and labelled
# each script "PipelineA_X", where "X" is the order of the script.

# Update 2026-12-21: Lara has refit the overall model to just use ICSI data
# for training with suspect M2 = 0 rows dropped (zero M2 despite 5 or more total eggs). 
# The scalar k is gone. Thresholds are the plain 10th-percentile whole number, 
# so no patient group pays out more than 10% by the model.
# Therefore, we have one additional script at the end: #8.

# 1
rmarkdown::render("R/PipelineA_01_fertility_data_prep.Rmd")

# 2
rmarkdown::render("R/PipelineA_02_modeling_statistics_with_select_models_and_recalib_preds.Rmd")

# 3
source("R/PipelineA_03_fertility_master_v7.1.R")

# 4
source("R/PipelineA_04_fertility_cumulative_prob_plots.R")

# 5
source("R/PipelineA_05_compare_2025_v2.R")

# 6
source("R/PipelineA_06_June17_revisions_CM.R")

# 7 
source("R/PipelineA_07_1_eligibility_flags.R")

# 8
source("R/PipelineA_08_egg_M2_refit_v2.R")


