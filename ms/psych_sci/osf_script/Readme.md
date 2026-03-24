This folder contains all the necessary scripts to reproduce the analyses in the manuscript. I separated the scripts into different steps and folders for clarity and organization. Because of data sharing regulation by Academia Sinica—the institute that conducts the Panel Study of Family Dynamics in Taiwan (PSFD)—I cannot share the raw data directly. They can be freely accessed through the PSFD website after sign-up (https://psfd.sinica.edu.tw/V2/?page_id=966&lang=en). Instead, I provide the code to clean the raw data and I also provide the cleaned data for all primary analyses. 

For the code the run, the project directory should be set to directory where the `osf_script` folder is located. 

To run the entire analyses based on the cleaned data (instead of raw data) and produce the effect plots, please use the `run_all.sh` script. 

# Step 1: Cleaning the data

- **Raw data is needed to run this code**. 
- Cleaning involves: 
    - Extract and rename variables 
    - Compute composite scores 
    - Merge data from different waves 
- The following information can get gleaned with the final product. You can also wait to Step 3 for the organized results.
    - Demographics (age, gender, social class)
    - Attribution rate across years 
    - Bivariate correlation among variables
- The `out` folder contains the cleaned data in long and wide formats 

# Step 2: Analyses

The primary analyses technique is the random-intercept lagged panel model. This model was run (a) first for each of the well-being facets to ensure there's enough variance in the within- and between-person components in well-being, (b) for estimating the effects of emotion regulation on the between-person component on well-being, and (c) for estimating the effects of emotion regulation on the within-person component on well-being. 

Additionally, for (b) and (c) I also tested the (i) robustness by including age, gender, and average across-time income as control variables, and (ii) the generalizability by including the interaction of these demographic variables with emotion regulation.

A function is provided to run all these analyses in the `model_func` folder, which allows users to specify the well-being facet, the within- or between-person component, and whether to include the demographic variables as control variables or as moderators. The one exception is with the moderation analyses involving gender. For this multi-group analysis, I first write a template syntax and substitute the necessary variables into the template. Two templates are provided for the emotional well-being and the other two facets, which differ in the number of measurement waves. They can be found in the `model_func` folder.

The data is the wide-format cleaned data from Step 1. The output is a Mplus .out file in the `out` folder. In the `out` folder, there are also the input files (.inp) and the data files (.dat) for Mplus. The .inp files contain the Mplus syntax for the analyses, and the .dat files contain the data in a format that Mplus can read. For those who are more familiar with Mplus than R, they can refer to those .inp and .dat files for replication within Mplus. 

Codes ending with "clt" are the robustness analyses. Codes ending with a demographic variable (i.e., gender, age, and income) are the generalizability analyses.

# Step 3: Organize 

Because the analyses produce many output files (e.g., within- and between-person, control vs. no control, etc.), I have separate codes to organize the results and visualize them. 

- For Table 1, see `org_desc`
- For the coefficients from Tables 2–4, see `org_results_main`
- For the coefficients from the robustness analyses, see `org_results_clt`
- For the coefficients from the generalizability analyses, see `org_results_mod`
- For Figure 2, see `plt_main`
- For the figure of effects controlling for covariates, see `plt_clt`

# Package dependencies

Please make sure to install the following packages before running the code. You can install them by running `install.packages("package_name")` in R.

- `tidyverse`
- `lubridate`
- `sjPlot`
- `MplusAutomation`
- `purrr`
- `ggpubr`
- `ggsci`
- `latex2exp`
- `varhandle`
- `haven`
- `rstatix`
- `officer` (not necessary if you don't want to produce a word table)
- `flextable` (not necessary if you don't want to produce a word table)
- `dotenv` (not necessary if you don't use the .env file)
