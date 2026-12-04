#main.R

#after navigating and setting the working directory to Code, the following will run the code to reproduce manuscript results

source("source_libraries_and_functions.R") #loads packages and sources functions

sessionInfo()
# R version 4.5.3 (2026-03-11 ucrt)
# Platform: x86_64-w64-mingw32/x64
# Running under: Windows 11 x64 (build 26200)

# Matrix products: default
# LAPACK version 3.12.1

# locale:
# [1] LC_COLLATE=English_United States.utf8 
# [2] LC_CTYPE=English_United States.utf8   
# [3] LC_MONETARY=English_United States.utf8
# [4] LC_NUMERIC=C                          
# [5] LC_TIME=English_United States.utf8    

# time zone: America/New_York
# tzcode source: internal

# attached base packages:
# [1] grid      stats     graphics  grDevices utils     datasets  methods  
# [8] base     

# other attached packages:
# [1] readxl_1.4.5        DescTools_0.99.60   viridis_0.6.5      
# [4] viridisLite_0.4.3   ggplot2_4.0.2       sf_1.1-0           
# [7] purrr_1.2.1         dplyr_1.2.0         data.table_1.18.2.1
# [10] lubridate_1.9.5     gridExtra_2.3       gridBase_0.4-7     
# [13] jsonlite_2.0.0      lattice_0.22-9     

# loaded via a namespace (and not attached):
# [1] generics_0.1.4     class_7.3-23       KernSmooth_2.23-26 hms_1.1.4         
# [5] magrittr_2.0.4     timechange_0.4.0   RColorBrewer_1.1-3 mvtnorm_1.4-2     
# [9] cellranger_1.1.0   Matrix_1.7-4       e1071_1.7-17       DBI_1.3.0         
# [13] httr_1.4.9         scales_1.4.0       cli_3.6.5          rlang_1.1.7       
# [17] expm_1.0-1         units_1.0-1        withr_3.0.2        otel_0.2.0        
# [21] rootSolve_1.8.2.4  tools_4.5.3        tzdb_0.5.0         lmom_3.3          
# [25] gld_2.6.8          Exact_3.3          forcats_1.0.1      boot_1.3-32       
# [29] vctrs_0.7.2        R6_2.6.1           proxy_0.4-29       lifecycle_1.0.5   
# [33] classInt_0.4-11    fs_2.1.0           MASS_7.3-65        pkgconfig_2.0.3   
# [37] pillar_1.11.1      gtable_0.3.6       glue_1.8.0         Rcpp_1.1.1        
# [41] haven_2.5.5        tibble_3.3.1       tidyselect_1.2.1   rstudioapi_0.19.0 
# [45] farver_2.1.2       readr_2.2.0        compiler_4.5.3     S7_0.2.1  

#Supplementary Information:

#reproduces Figure S1: flow rate reanalysis using Scorza et al. 2022 Sci. Dat.
source("Flow_rate_analysis.R")
#output includes inferred flow rate model parameters in Eq 1 and Figure S2 - Figures/FlowRateAnalysis.pdf

#reproduces Figure S2, S3: cross-correlation analysis
source("CCF_analysis.R")
#output Figure S2 - Figures/FigSuppCrossCorr.pdf
#output Figure S3 - Figures/FigSuppCrossCorr_afterFT.pdf

#reproduce Figure S4: covariant frequency heatplot
source("FigureCovariants.R")
#ouput includes Figure S4 - Figures/UK_covariants_combined.pdf

#Main manuscript:
#reproduce Figure 1: alignment of infection proxies
source("Figure_Timeseries_CCF.R") 
#output Figure 1 - Figures/Fig_ts_data.pdf

#reproduce Figure 2: CIS and ww estimated prevalence alignment national and subnational
source("load_plot_subnational_CIS_wMap.R")
#output Figure 2 - Figures/Figure_cis_ww_est.pdf

#reproduce Figure 3, 4 and SI Tables: national and subnational variant regressions at 25,50,75%.
source("phs_sepa_regressions_with_CIS.R") #note calls FigureRegressions.R and FigureSlidingRegression.R
#output Figure 3 - Figures/Figure_cis_ww_regression_phs.pdf
#output Figure S5 - Figures/Figure_cis_ww_regression_sepa.pdf
#output Figure S6 - Figures/Regresson_slopes_combined.pdf
#output Figure 4 - Figures/Figure_variant_eval.pdf
#output Figure S7 - Figures/Figure_variant_eval_summary.pdf
#output SI Tables - Tables/... .csv


