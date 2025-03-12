# path = "sp9-ricpm_change"
dv_short = "le"
var_xs = c("t12_supp_pos", "t12_supp_neg", "t12_reap_comp")
var_y = "overall_life_eval"
modx = "t12_age"
y_waves = 5
cov = c()
base = F
standardize = T
#cat(str_mod)

# Dual change model 
if (!require("tidyverse")) install.packages("tidyverse")
if (!require("MplusAutomation")) install.packages("MplusAutomation")
if (!require("insight")) install.packages("insight")

vec_var_y = str_c("t", 1:y_waves, "_", var_y)
# Define latent variables for initial level and latent change scores
mod_within_waves = c()
for (t in 1:y_waves){
    mod_within_wave_t = str_c("y", t, " BY ", vec_var_y[t], "@1;")     
    mod_within_waves = c(mod_within_waves, mod_within_wave_t)
}
mod_obs_set_0_mean = str_c("[t1_", var_y, "-t", last(y_waves), "_", var_y, "@0];")
mod_obs_est_var = str_c("t1_", var_y, "-t", last(y_waves), "_", var_y, ";")
mod_latent_set_0_var = str_c("y1-y", last(y_waves), "@0;")
mod_latent_set_0_mean = str_c("[y1-y", last(y_waves), "@0];")

# Difference scores 
var_latent_y = str_c("y", c(1:y_waves))
var_latent_yd = str_c("yd", c(1:y_waves))
mod_diff_fac = str_c(var_latent_yd, " BY ", var_latent_y, "@1;")
mod_diff_fac = mod_diff_fac[-1]
mod_diff_fac_set_0_mean = str_c("[yd2-yd", last(y_waves), "@0];")
mod_diff_fac_set_0_var = str_c("yd2-yd", last(y_waves), "@0;")

# Auto-regression 
mod_lagged = c()
for (t in 2:y_waves){
    mod_lagged_t = str_c("y", t, " ON y", t-1, "@1;")
    mod_lagged = c(mod_lagged, mod_lagged_t)
}

# proportional change
mod_prop_change = c()
for (t in 2:y_waves){
    mod_prop_change_t = str_c("yd", t, " ON y", t-1, "(b);")
    mod_prop_change = c(mod_prop_change, mod_prop_change_t)
}

# Constant change 
mod_cons_change = str_c("gy BY ", str_c("yd2-yd", y_waves, collapse = " "), "@1;")
mod_est_cons_var_mean = "[gy]; gy;"

mod_random_int = "iy BY y1@1;"
mod_random_int_var_mean = "[iy]; iy;" 

# Including ER 
mod_ER_predicotrs_ini_level = str_c("iy on ", str_c(var_xs, collapse = " "), ";")
#mod_ER_predicotrs = str_c("gy on ", str_c(var_xs, collapse = " "), ";") # Constant change 
prop_change = str_extract_all(mod_prop_change, "yd[1-5]") %>% unlist() 
mod_ER_predicotrs = str_c(str_c(prop_change[1], last(prop_change), sep = "-"), " on ", str_c(var_xs, collapse = " "), ";") # Prop

mod_combine = c(mod_within_waves, mod_obs_set_0_mean, mod_obs_est_var, mod_latent_set_0_var, mod_latent_set_0_mean, mod_diff_fac, mod_diff_fac_set_0_mean, mod_diff_fac_set_0_var, mod_lagged, mod_prop_change, mod_cons_change, mod_est_cons_var_mean, mod_random_int, mod_random_int_var_mean, mod_ER_predicotrs)
mod_combine = mod_combine %>% str_wrap(width = 80)
str_mod = str_c(mod_combine, collapse = "\n")
########


df = read_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")

data = 
      df %>% 
      select(matches(str_c("t[1-2][0-8]_",var_y)), all_of(var_xs), id_house, id_ind) %>% 
      select(-contains("z_")) %>% 
      select(-starts_with("t22")) 
colnames(data)[1:5] = str_remove(colnames(data)[1:5], "t[1-2][0-8]") %>% str_c(str_c("t", c(1:5)), .)

str_var_para = "IDVARIABLE = id_ind; CLUSTER = id_house;"
str_var_para_usev = str_c("USEVARIABLES = ", str_c(colnames(data), collapse = " "), ";") %>% str_wrap(width = 80)
str_var_para = str_c("\n", str_var_para_usev, "\n", str_var_para)

str_output = "STANDARDIZED"

mod_obj = 
    mplusObject(
        rdata = data, 
        TITLE = "LSCM-constant_change", 
        MODEL = str_mod, 
        VARIABLE = str_var_para, 
        ANALYSIS = "ESTIMATOR = MLR; MODEL = NOCOV; Type = Complex;", 
        OUTPUT = str_output)

str_inp_path = str_c("analysis/func/LSCM_basic", ".inp")

mod_fit = mplusModeler(mod_obj,
            modelout = str_inp_path, 
            writeData = "always", 
            hashfilename = F,
            run = 1)
str_out_path = str_replace(str_inp_path, ".inp", ".out")
mod_out = readModels(str_out_path) 
mod_out$summaries

# df = read_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")
# data = 
#       df %>% 
#       select(matches(str_c("t[1-2][0-8]_",var_y)), 
#              all_of(c(var_x1,var_x2, var_x3)), id_house, id_ind) %>% 
#       select(-contains("z_")) %>% 
#       select(-starts_with("t22")) 
# colnames(data)[1:5] = str_remove(colnames(data)[1:5], "t[1-2][0-8]") %>% str_c(str_c("t", c(1:5)), .)
# colnames(data)
# data = data %>% select(1:5, id_house, id_ind) 

# str_mod = read_lines("analysis/func/constant_change_temp.txt")
# str_mod = str_mod %>% 
#     str_replace_all("y_obs1", str_c("t1_", var_y)) %>% 
#     str_replace_all("y_obs2", str_c("t2_", var_y)) %>% 
#     str_replace_all("y_obs3", str_c("t3_", var_y)) %>% 
#     str_replace_all("y_obs4", str_c("t4_", var_y)) %>%
#     str_replace_all("y_obs5", str_c("t5_", var_y)) %>% 
#     str_trim() %>% 
#     str_wrap(width = 80) %>% 
#     str_c(collapse = "\n")

# str_var_para = "IDVARIABLE = id_ind; CLUSTER = id_house;"
# str_var_para_usev = str_c("USEVARIABLES = ", str_c(colnames(data), collapse = " "), ";") %>% str_wrap(width = 80)
# str_var_para = str_c("\n", str_var_para_usev, "\n", str_var_para)

# str_output = "STANDARDIZED"

# mod_obj = 
#     mplusObject(
#         rdata = data, 
#         TITLE = "LSCM-constant_change", 
#         MODEL = str_mod, 
#         VARIABLE = str_var_para, 
#         ANALYSIS = "ESTIMATOR = MLR; MODEL = NOCOV; Type = Complex;", 
#         OUTPUT = str_output)

# str_inp_path = str_c("analysis/func/LSCM_c_change", ".inp")

# mod_fit = mplusModeler(mod_obj,
#             modelout = str_inp_path, 
#             writeData = "always", 
#             hashfilename = F,
#             run = 1)

# mod_out = readModels(str_out_path) 




# F_RICMP = function(data, var_xs, var_y, y_waves = 5, cov = c(), path = NULL, mod_type = NULL, dv_short = NULL, modx = NA_character_, standardize = T){

#     if (standardize){
#         data = data %>% mutate(across(c(everything(), -id_house, -id_ind), \(x) scale(x, scale = T) %>% as.numeric())) 
#     }

#     # Load libraries 
#     if (!require("tidyverse")) install.packages("tidyverse")
#     if (!require("MplusAutomation")) install.packages("MplusAutomation")
#     if (!require("insight")) install.packages("insight")

#     # Write model 
#     ####################
#     vec_var_y = str_c("t", 1:y_waves, "_", var_y)
#     mod_ri_waves = paste(str_c("t", str_c(1:y_waves), "_" , var_y, "@1"), collapse = " ")
#     mod_ri = str_c("RIy BY ", mod_ri_waves, ";")
    
#     mod_within_waves = c()
#     for (t in 1:y_waves){
#         mod_within_wave_t = str_c("wy", t, " BY ", vec_var_y[t], "@1;")    
#         mod_within_waves = c(mod_within_waves, mod_within_wave_t)
#     }
#     mod_measurment_error = str_c(vec_var_y[1], "-", vec_var_y[y_waves], "@0", ";")
    
#     mod_lagged = c()
#     for (t in 2:y_waves){
#         mod_lagged_t = str_c("wy", t, " ON wy", t-1, ";")
#         mod_lagged = c(mod_lagged, mod_lagged_t)
#     }

#     if (mod_type == "resid"){
#         dv = str_c("wy1-", "wy", y_waves)
#         }else if (mod_type == "obs"){
#         dv = str_c(vec_var_y[1], "-", vec_var_y[y_waves])
#         }else if (mod_type == "ri"){
#         dv = "RIy"}

#     mod_effects = str_c(dv, " ON ", str_c(var_xs, collapse = " ") , ";")

#     if (length(cov) > 0){
#         mod_cov = str_c(dv, " ON ", str_c(cov, collapse = " ") , ";")
#     }else {
#        mod_cov = " "
#     }

#     ####################
#     mod_combine = c(mod_ri, " ", mod_within_waves, " ", mod_measurment_error, " ", mod_lagged, " ", mod_effects, " ", mod_cov)
#     mod_combine = mod_combine %>% str_wrap(width = 80)
#     str_mod = str_c(mod_combine, collapse = "\n")
#     # Title 
#     str_title = str_c(mod_type, "_", dv_short)

#     # Output parameters 
#     str_output = "stdyx CINTERVAL"


#     if (!is.na(modx)){
#         mod_modx = str_c(dv, " ON ", str_c(modx, collapse = " ") , ";")
#         for (var_x in var_xs){
#             if (str_detect(var_x, "pos")){
#                 str_int_pos = str_c("SupPos_", str_remove(modx, "t12_"))
#             } else if(str_detect(var_x, "neg")){
#                 str_int_neg = str_c("SupNeg_", str_remove( modx, "t12_"))
#             } else if(str_detect(var_x, "reap")){
#                 str_int_reap = str_c("Reap_", str_remove(modx, "t12_"))
#             }}
#         str_int_all = str_c(str_int_pos, str_int_neg, str_int_reap, sep = " ")
#         mod_interaction = str_c(dv, " ON ", str_int_all , ";")
#         str_mod = str_c(str_mod, "\n", mod_modx, "\n", mod_interaction)
#         str_title = str_c(str_title, "_", str_remove(modx, "t12_"))
#     }
#     else {
#         str_int_all = " "
#     }

#     # Paths
#     str_inp_path = str_c("analysis/", path, "/src/mplus/", str_title, ".inp")
#     str_out_path = str_replace(str_inp_path, ".inp", ".out")

#     str_var_para = "IDVARIABLE = id_ind; CLUSTER = id_house;"
#     if (!is.na(modx)){
#         str_var_para_usev = str_c("USEVARIABLES = ", str_c(colnames(data), collapse = " "), " ", str_int_all, ";") %>% str_wrap(width = 80)
#         str_var_para = str_c("\n", str_var_para_usev, "\n", str_var_para)
#     } 
#     if (!is.na(modx)){
#         str_var_para_define_pos_age = str_c("SupPos_age = ", str_c(str_subset(var_xs, "pos"), "*", modx),";")
#         str_var_para_define_neg_age = str_c("SupNeg_age = ", str_c(str_subset(var_xs, "neg"), "*", modx),";")
#         str_var_para_define_reap_age = str_c("Reap_age = ", str_c(str_subset(var_xs, "reap"), "*", modx),";")
#         str_var_para_define = str_c(str_var_para_define_pos_age, " ", str_var_para_define_neg_age, " ", str_var_para_define_reap_age)
#         str_var_para_define = str_wrap(str_var_para_define, width = 80)
#     } else {
#         str_var_para_define = " "
#         modx = NULL
#     }

#     str_corr = ""
#     vars = c(var_xs, modx, str_int_all, cov)
#     for (i in 1:(length(vars) - 1)) {
#         current <- vars[i]
#         rest <- vars[(i+1):length(vars)]
#         # Construct the string for the current iteration
#         str_corr = paste0(str_corr, current, " with ", paste(rest, collapse = " "), "; ")
#     }
#     str_corr = str_wrap(str_corr, width = 80)
#     str_mod = str_c(str_mod, "\n", str_corr)

#     mod_obj = 
#         mplusObject(
#             rdata = data, 
#             TITLE = str_title, 
#             MODEL = str_mod, 
#             VARIABLE = str_var_para, 
#             ANALYSIS = "ESTIMATOR = MLR; MODEL = NOCOV; Type = Complex;", 
#             DEFINE = str_var_para_define,
#             OUTPUT = str_output)

#     mod_fit = mplusModeler(mod_obj,
#                 modelout = str_inp_path, 
#                 writeData = "always", 
#                 hashfilename = F,
#                 run = 1)

#     mod_out = readModels(str_out_path) 

#     print_color((str_c("Output file: " , str_out_path, "\n")), color = "cyan")
#     return(mod_out)
# }

# # # Test 
# # path = "sp9-ricpm_change"
# # mod_type = "resid"
# # dv_short = "LE"
# # var_xs = c("t12_supp_pos", "t12_supp_neg", "t12_reap_comp")
# # var_y = "overall_life_eval"
# # modx = "t12_age"
# # y_waves = 5
# # cov = c()
# # cat(str_mod)

