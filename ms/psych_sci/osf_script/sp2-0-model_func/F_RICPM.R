# Compose a fuction to run the random intercept lagged-panel model (RILPM) in Mplus 8 

# This function takes in the input of 
# - data: the data frame containing the variables
# - var_xs: the independent variables (predictors)
# - var_y: the dependent variable (outcome)
# - y_waves: the number of waves (time points) for the dependent variable
# - cov: the covariates to be included in the model
# - cov_ER: whether to include the covariates for emotion regulation  

# User needs to specify 
# - the path to save the Mplus input and output files 
# - the type of model (e.g., "resid", "obs", "ri"), 
# - a short name for the dependent variable, 
# - whether to include a moderator variable (modx) for testing generalizability 

F_RICMP = function(data, var_xs, var_y, y_waves = 5, cov = c(), cov_ER = FALSE , path = NULL, mod_type = NULL, dv_short = NULL, modx = NA_character_, income_by_wave = F, standardize = F, base = F){

    if (standardize){
        data = data %>% mutate(across(c(everything(), -id_house, -id_ind), \(x) scale(x, scale = T) %>% as.numeric())) 
    }

    # Load libraries 
    if (!require("tidyverse")) install.packages("tidyverse")
    if (!require("MplusAutomation")) install.packages("MplusAutomation")
    if (!require("insight")) install.packages("insight")

    # Write model 
    ####################
    vec_var_y = str_c("t", 1:y_waves, "_", var_y)
    mod_ri_waves = paste(str_c("t", str_c(1:y_waves), "_" , var_y, "@1"), collapse = " ")
    mod_ri = str_c("RIy BY ", mod_ri_waves, ";")
    
    mod_within_waves = c()
    for (t in 1:y_waves){
        mod_within_wave_t = str_c("wy", t, " BY ", vec_var_y[t], "@1;")    
        mod_within_waves = c(mod_within_waves, mod_within_wave_t)
    }
    mod_measurment_error = str_c(vec_var_y[1], "-", vec_var_y[y_waves], "@0", ";")
    
    mod_lagged = c()
    for (t in 2:y_waves){
        mod_lagged_t = str_c("wy", t, " ON wy", t-1, ";")
        mod_lagged = c(mod_lagged, mod_lagged_t)
    }

    if (mod_type == "resid"){
        dv = str_c("wy1-", "wy", y_waves)
        }else if (mod_type == "obs"){
        dv = str_c(vec_var_y[1], "-", vec_var_y[y_waves])
        }else if (mod_type == "ri"){
        dv = "RIy"}

    if (base == F){ # Not a base model (including predictors)
        mod_effects = str_c(dv, " ON ", str_c(var_xs, collapse = " "))
        if (mod_type == "resid"){ # label effects 
            if (y_waves == 5){
                mod_effects = str_c(mod_effects, " (b1-b15)") 
            }else if (y_waves == 3){
                mod_effects = str_c(mod_effects, " (b1-b9)") 
            }
        }else{
            mod_effects = str_c(mod_effects, " (b1-b3)") 
        }

        mod_effects = str_c(mod_effects , ";")
    }else{
        mod_effects = " "
    }

    if (length(cov) > 0){
        if (cov_ER == TRUE){
            if(mod_type == "resid"){
                dv_last_w = dv %>% str_remove("wy1-")
                mod_cov = str_c(dv_last_w, " ON ", str_c(cov, collapse = " ") , ";")}
            }else if (mod_type == "ri"){
                mod_cov = str_c(dv, " ON ", str_c(cov, collapse = " ") , ";")
                }else if ("t1_income" %in% cov) { # Control for income at each wave; for the between-person model, control for the mean income 
            mod_cov = c()
            for (t in 1:y_waves){
                mod_cov_t = str_c("wy", t, " ON ", str_c(cov, collapse = " ") , ";")
                mod_cov = c(mod_cov, mod_cov_t)
            }
        }else{
            mod_cov = str_c(dv, " ON ", str_c(cov, collapse = " ") , ";")
        }
    }else {
       mod_cov = " "
    }

    ####################
    mod_combine = c(mod_ri, " ", mod_within_waves, " ", mod_measurment_error, " ", mod_lagged, " ", mod_effects, " ", mod_cov)
    mod_combine = mod_combine %>% str_wrap(width = 80)
    str_mod = str_c(mod_combine, collapse = "\n")
    
    # Title 
    if (base){
        str_title = str_c("base_", dv_short)
    }else{
        str_title = str_c(mod_type, "_", dv_short)
    }
    # Output parameters 
    str_output = "stdyx CINTERVAL"


    if (!is.na(modx)){
        if (income_by_wave == F){
            mod_modx = str_c(dv, " ON ", str_c(modx, collapse = " ") , ";")
            for (var_x in var_xs){
                if (str_detect(var_x, "pos")){
                    str_int_pos = str_c("SupPos_", str_remove(modx, "t12_"))
                } else if(str_detect(var_x, "neg")){
                    str_int_neg = str_c("SupNeg_", str_remove( modx, "t12_"))
                } else if(str_detect(var_x, "reap")){
                    str_int_reap = str_c("Reap_", str_remove(modx, "t12_"))
                }}
            str_int_all = str_c(str_int_pos, str_int_neg, str_int_reap, sep = " ")
            if (mod_type == "resid" & y_waves == 5){
                mod_interaction = str_c(dv, " ON ", str_int_all , " (m1-m15);")
            }else if (mod_type == "resid" & y_waves == 3){
                mod_interaction = str_c(dv, " ON ", str_int_all , " (m1-m9);")
            }else{
                mod_interaction = str_c(dv, " ON ", str_int_all , " (m1-m3);")
            }
            str_mod = str_c(str_mod, "\n", mod_modx, "\n", mod_interaction)
            str_title = str_c(str_title, "_", str_remove(modx, "t12_"))
        }else{ # Using income as each wave as a moderator 
            mod_modx = c()
            str_int_all = c()
            para_lable = 1
            str_income = str_c("t", 1:y_waves, "_", modx)
            for (t in 1:y_waves){
                str_int_pos_t =  str_c("SupPos_", str_income[t])
                str_int_neg_t =  str_c("SupNeg_", str_income[t])
                str_int_reap_t =  str_c("Reap_", str_income[t])
                str_int_all_t = str_c(str_int_pos_t, str_int_neg_t, str_int_reap_t, sep = " ")
                str_int_all = str_c(str_int_all, str_int_all_t, sep = " ")
                para_name = str_c("(m", para_lable, "-m", para_lable+2, ")")
                para_lable = para_lable+3
                mod_modx_t = str_c("wy", t, " ON ", " ",str_int_all_t, para_name ,";")
                mod_modx_income_t = str_c("wy", t, " ON ", str_income[t], ";")
                mod_modx = c(mod_modx, mod_modx_t, mod_modx_income_t)
            }
            str_moderator = str_c(mod_modx, collapse = "\n")
            str_mod = str_c(str_mod, "\n", str_moderator)
        }
    }else {
        str_int_all = " "
    }

    # Paths
    str_inp_path = str_c(path, "/" ,str_title, ".inp")
    str_out_path = str_replace(str_inp_path, ".inp", ".out")

    str_var_para = "IDVARIABLE = id_ind; CLUSTER = id_house;"
    if (!is.na(modx)){
        str_var_para_usev = str_c("USEVARIABLES = ", str_c(colnames(data), collapse = " "), " ", str_int_all, ";") %>% str_wrap(width = 80)
        str_var_para = str_c("\n", str_var_para_usev, "\n", str_var_para)
    } 
    if (!is.na(modx)){
        if (income_by_wave == F){
            str_var_para_define_pos_modx = str_c(str_c("SupPos_", modx), "= ", str_c(str_subset(var_xs, "pos"), "*", modx),";")
            str_var_para_define_neg_modx = str_c(str_c("SupNeg_", modx), "= ", str_c(str_subset(var_xs, "neg"), "*", modx),";")
            str_var_para_define_reap_modx = str_c(str_c("Reap_", modx), "= ", str_c(str_subset(var_xs, "reap"), "*", modx),";")
            str_var_para_define = str_c(str_var_para_define_pos_modx, str_var_para_define_neg_modx, str_var_para_define_reap_modx)    
        }else{ # Define parameters for income interaction at each wave
            str_var_para_define_pos_modx = c()
            str_var_para_define_neg_modx = c()
            str_var_para_define_reap_modx = c()
            for (t in 1:y_waves){
                str_int_pos_t =  str_c("SupPos_", str_income[t], "= ", str_c(str_subset(var_xs, "pos"), "*", str_income[t]), ";")
                str_var_para_define_pos_modx = c(str_var_para_define_pos_modx, str_int_pos_t)
                str_int_neg_t =  str_c("SupNeg_", str_income[t], "= ", str_c(str_subset(var_xs, "neg"), "*", str_income[t]), ";")
                str_var_para_define_neg_modx = c(str_var_para_define_neg_modx, str_int_neg_t)
                str_int_reap_t =  str_c("Reap_", str_income[t], "= ", str_c(str_subset(var_xs, "reap"), "*", str_income[t]), ";")
                str_var_para_define_reap_modx = c(str_var_para_define_reap_modx, str_int_reap_t)
            }
            str_var_para_define = str_c(str_var_para_define_pos_modx, str_var_para_define_neg_modx, str_var_para_define_reap_modx, collapse = " ")    
        }
        str_var_para_define = str_wrap(str_var_para_define, width = 80)
        # Simple slopes
        str_model_constraint_new_m = "NEW(LOW_M MED_M HIGH_M " 
        if (mod_type == "ri"){
            str_model_constraint_new_sim_slopes  = "LO_SPE MED_SPE HI_SPE LO_SNE MED_SNE HI_SNE LO_REAP MED_REAP HI_REAP);"

            str_model_constraint_spe = "LO_SPE = b1 + m1*LOW_M; MED_SPE = b1 + m1*MED_M; HI_SPE = b1 + m1*HIGH_M;"
            str_model_constraint_sne = "LO_SNE = b2 + m2*LOW_M; MED_SNE = b2 + m2*MED_M; HI_SNE = b2 + m2*HIGH_M;"
            str_model_constraint_reap = "LO_REAP = b3 + m3*LOW_M; MED_REAP = b3 + m3*MED_M; HI_REAP = b3 + m3*HIGH_M;"
            str_model_constraint_all_er = str_c(str_model_constraint_spe, str_model_constraint_sne, str_model_constraint_reap)

        }else if (mod_type == "resid") {
            SPE = str_c(c("L", "M", "H"), "SPE", sep = "_") %>% rep(each = y_waves) %>% str_c(str_c("W", rep(1:y_waves, 3)))
            SPE_L = SPE %>% str_subset("L_") %>% str_c(str_c(" = b", seq(1, y_waves*3, 3), " + m", seq(1, y_waves*3, 3), "*LOW_M;"))
            SPE_M = SPE %>% str_subset("M_") %>% str_c(str_c(" = b", seq(1, y_waves*3, 3), " + m", seq(1, y_waves*3, 3), "*MED_M;"))
            SPE_H = SPE %>% str_subset("H_") %>% str_c(str_c(" = b", seq(1, y_waves*3, 3), " + m", seq(1, y_waves*3, 3), "*HIGH_M;"))
            SNE = str_c(c("L", "M", "H"), "SNE", sep = "_") %>% rep(each = y_waves) %>% str_c(str_c("W", rep(1:y_waves, 3)))
            SNE_L = SNE %>% str_subset("L_") %>% str_c(str_c(" = b", seq(2, y_waves*3, 3), " + m", seq(2, y_waves*3, 3), "*LOW_M;"))
            SNE_M = SNE %>% str_subset("M_") %>% str_c(str_c(" = b", seq(2, y_waves*3, 3), " + m", seq(2, y_waves*3, 3), "*MED_M;"))
            SNE_H = SNE %>% str_subset("H_") %>% str_c(str_c(" = b", seq(2, y_waves*3, 3), " + m", seq(2, y_waves*3, 3), "*HIGH_M;"))
            REAP = str_c(c("L", "M", "H"), "REAP", sep = "_") %>% rep(each = y_waves) %>% str_c(str_c("W", rep(1:y_waves, 3)))
            REAP_L = REAP %>% str_subset("L_") %>% str_c(str_c(" = b", seq(3, y_waves*3, 3), " + m", seq(3, y_waves*3, 3), "*LOW_M;"))
            REAP_M = REAP %>% str_subset("M_") %>% str_c(str_c(" = b", seq(3, y_waves*3, 3), " + m", seq(3, y_waves*3, 3), "*MED_M;"))
            REAP_H = REAP %>% str_subset("H_") %>% str_c(str_c(" = b", seq(3, y_waves*3, 3), " + m", seq(3, y_waves*3, 3), "*HIGH_M;"))
            str_model_constraint_new_sim_slopes = str_c(str_c(SPE, collapse = " "), str_c(SNE, collapse = " "), str_c(REAP, collapse = " "), sep = " ") %>% str_c(");") 
            str_model_constraint_all_er = str_c(SPE_L, SPE_M, SPE_H, SNE_L, SNE_M, SNE_H, REAP_L, REAP_M, REAP_H, collapse = " ") 
            
        }
        str_model_constraint_new = str_c(str_model_constraint_new_m, str_model_constraint_new_sim_slopes)
        
        str_model_constraint_m_levels = "LOW_M = -1; MED_M = 0; HIGH_M = 1;"
                
        str_model_constraint = str_c(str_model_constraint_new, str_model_constraint_m_levels, str_model_constraint_all_er)
        str_model_constraint = str_wrap(str_model_constraint, width = 80)
    } else {
        str_var_para_define = " "
        modx = NULL
        str_model_constraint = " "
    }

    str_corr = ""
    if (income_by_wave == T){
            modx = str_income
        }
    vars = c(var_xs, modx, str_int_all, cov)
    for (i in 1:(length(vars) - 1)) {
        current <- vars[i]
        rest <- vars[(i+1):length(vars)]
        # Construct the string for the current iteration
        str_corr = paste0(str_corr, current, " with ", paste(rest, collapse = " "), "; ")
    }
    str_corr = str_wrap(str_corr, width = 80)
    str_mod = str_c(str_mod, "\n", str_corr)

    mod_obj = 
        mplusObject(
            rdata = data, 
            TITLE = str_title, 
            MODEL = str_mod, 
            VARIABLE = str_var_para, 
            ANALYSIS = "ESTIMATOR = MLR; MODEL = NOCOV; Type = Complex;", 
            DEFINE = str_var_para_define,
            MODELCONSTRAINT = str_model_constraint,
            OUTPUT = str_output)

    mod_fit = mplusModeler(mod_obj,
                modelout = str_inp_path, 
                writeData = "always", 
                hashfilename = F,
                run = 1)

    mod_out = readModels(str_out_path) 

    print_color((str_c("Output file: " , str_out_path, "\n")), color = "cyan")
    return(mod_out)
}
