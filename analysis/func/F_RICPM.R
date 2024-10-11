F_RICMP = function(data, var_xs, var_y, y_waves = 5, cov = c(), path = NULL, mod_type = NULL, dv_short = NULL){

    # Load libraries 
    if (!require("tidyverse")) install.packages("tidyverse")
    if (!require("MplusAutomation")) install.packages("MplusAutomation")
    if (!require("insight")) install.packages("insight")

    # Write model 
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
        dv = str_c("wy1-", "wy", y_waves)}
    else if (mod_type == "obs"){
        dv = str_c(vec_var_y[1], "-", vec_var_y[y_waves])}
    else if (mod_type == "ri"){
        dv = "RIy"}

    mod_effects = str_c(dv, " ON ", str_c(var_xs, collapse = " ") , ";")

    if (length(cov) > 0){
        str_cov_combine = str_c(cov, collapse = " ")
        mod_cov = str_c(dv, " ON ", str_c(cov, collapse = " ") , ";")
    }
    else {
       mod_cov = " "
    }

    mod_combine = c(mod_ri, " ", mod_within_waves, " ", mod_measurment_error, " ", mod_lagged, " ", mod_effects, " ", mod_cov)
    mod_combine = mod_combine %>% str_wrap(width = 80)
    str_mod = str_c(mod_combine, collapse = "\n")

    # # Replace y at each wave
    # for (t in 1:y_waves){
    #     y_t = vec_var_y[t]
    #     y_replace = str_c("(?<!\\w)y", t, "(?!\\w)")
    #     str_mod = str_replace_all(str_mod, y_replace, str_c(" ", y_t))
    # }    
    
    # # Replace x with ER 
    # str_mod = str_replace_all(str_mod, "x1", var_xs[1])
    # str_mod = str_replace_all(str_mod, "x2", var_xs[2])
    # str_mod = str_replace_all(str_mod, "x3", var_xs[3])

    # Make sure the model is wrapped at 80 characters
    #str_mod = str_mod %>% str_wrap(width = 80)
    #str_mod = str_c(str_mod, collapse = "\n")

    # Title 
    str_title = str_c(mod_type, "_", dv_short)

    # Output parameters 
    str_output = "stdyx CINTERVAL"

    # Paths
    str_inp_path = str_c("analysis/", path, "/src/mplus/", str_title, ".inp")
    str_out_path = str_replace(str_inp_path, ".inp", ".out")

    mod_obj = 
        mplusObject(
            rdata = data, 
            TITLE = str_title, 
            MODEL = str_mod, 
            VARIABLE = "IDVARIABLE = id_ind; CLUSTER = id_house;", 
            ANALYSIS = "ESTIMATOR = MLR; MODEL = NOCOV; Type = Complex;", 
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

# # Test 
# path = "sp9-ricpm_change"
# mod_type = "resid"
# dv_short = "LE"
# var_xs = c("t12_supp_pos", "t12_supp_neg", "t12_reap_comp")
#var_y = "overall_life_eval"

# cat(str_mod)

