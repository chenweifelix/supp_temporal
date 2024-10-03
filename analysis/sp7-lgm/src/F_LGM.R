F_LGM = function(data, var_xs, var_y, S_I_cor = T, cov = c()){

    if (!require("tidyverse")) install.packages("tidyverse")
    if (!require("MplusAutomation")) install.packages("MplusAutomation")

    if(length(var_xs) == 1){
        if(length(cov) == 0){
            str_mod = read_lines("./analysis/sp7-lgm/src/mplus/mod_temp_1x.txt") %>% str_c(collapse = "\n")
            str_mod = str_replace_all(str_mod, "x1", var_xs)
            str_title = str_c(var_y, "_on_", var_xs)
        }else if (length(cov) == 1){
            str_mod = read_lines("./analysis/sp7-lgm/src/mplus/mod_temp_1x_cov.txt") %>% str_c(collapse = "\n")
            str_mod = str_replace_all(str_mod, "x1", var_xs)
            str_mod = str_replace_all(str_mod, "z1", cov)
            str_title = str_c(var_y, "_", var_xs, "-", cov)
            }
           else if(length(cov) == 2){
            str_mod = read_lines("./analysis/sp7-lgm/src/mplus/mod_temp_1x_cov2.txt") %>% str_c(collapse = "\n")
            str_mod = str_replace_all(str_mod, "x1", var_xs)
            str_mod = str_replace_all(str_mod, "z1", cov[1])
            str_mod = str_replace_all(str_mod, "z2", cov[2])
            str_title = str_c(var_y, "_", var_xs, "-2covs")
            }
        }
    else if(length(var_xs) == 2){
        str_mod = read_lines("./analysis/sp7-lgm/src/mplus/mod_temp_2x.txt") %>% str_c(collapse = "\n")
        str_mod = str_replace_all(str_mod, "x1", var_xs[1])
        str_mod = str_replace_all(str_mod, "x2", var_xs[2])
        
        vars_comb = str_c(var_xs, collapse = "_")
        str_title = str_c(var_y, "_on_", vars_comb)
    }
    else if(length(var_xs) == 3){
        str_mod = read_lines("./analysis/sp7-lgm/src/mplus/mod_temp_3x.txt") %>% str_c(collapse = "\n")
        str_mod = str_replace_all(str_mod, "x1", var_xs[1])
        str_mod = str_replace_all(str_mod, "x2", var_xs[2])
        str_mod = str_replace_all(str_mod, "x3", var_xs[3])        
        vars_comb = str_c(var_xs, collapse = "_")
        str_title = str_c(var_y, "_on_all_ER")
        if (length(cov) == 1){
            str_mod = str_mod %>% str_c(., "\n", "i on ", cov, ";")
            str_mod = str_mod %>% str_c(., "\n", "s on ", cov, ";")
            str_title = str_c(var_y, "_on_all_ER_cov")
    }}

    if(S_I_cor == F){
        str_mod = read_lines("./analysis/sp7-lgm/src/mplus/mod_temp_1x_SI_no_cor.txt") %>% str_c(collapse = "\n")
        str_mod = str_replace_all(str_mod, "x1", var_xs)
        str_title = str_c(var_y, "_on_", var_xs, "SI_no_cor")  
    }

    str_mod = str_replace_all(str_mod, "y", var_y)
    str_output = "stdyx CINTERVAL"
    str_inp_path = str_c("analysis/sp7-lgm/src/mplus/", str_title, ".inp")
    str_out_path = str_replace(str_inp_path, ".inp", ".out")

    lgm_obj = 
        mplusObject(
            rdata = data, 
            TITLE = str_title, 
            MODEL = str_mod,
            OUTPUT = str_output, 
            ANALYSIS = "ESTIMATOR = MLR")

    lgm_fit = mplusModeler(lgm_obj,
                modelout = str_inp_path, 
                writeData = "always", 
                hashfilename = F,
                run = 1)

    mod_out = readModels(str_out_path) 

    insight::print_color((str_c("Output file: " , str_out_path, "\n")), color = "cyan")
    return(mod_out)
}

