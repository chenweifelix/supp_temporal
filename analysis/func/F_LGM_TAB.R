F_LGM_TAB = function(vars, var_y){
    
    if (!require("insight")) install.packages("insight")
    if (!require("varhandle")) install.packages("varhandle")
    if (!require("tidyverse")) install.packages("tidyverse")

    path_root = "analysis/lgm_sim/"
    if (length(vars) == 1){
        str_title = str_c(var_y, "_on_", vars)
        str_out_path = str_c("codes/mplus/", str_title, ".out")
    } else {
        vars_comb = str_c(vars, collapse = "_")
        str_title = str_c(var_y, "_on_", vars_comb)
        str_out_path = str_c("codes/mplus/", str_title, ".out")
    }

    mod_out = readModels(str_c(path_root, str_out_path))
    tab_para = mod_out$parameters
    tab_para_p = 
        tab_para[[1]] %>% 
        mutate(across(everything(), \(x) ifelse(check.numeric(x), as.numeric(x), x)))%>% 
        mutate(sig = 
            ifelse(pval >= .10, " ", 
            ifelse(pval < .10 & pval >= .05, "†", 
            ifelse(pval < .05 & pval >= .01, "*", 
            ifelse(pval < .01 & pval >= .001, "**", 
            ifelse(pval < .001, "***", "NA")))))) 

    output = tab_para_p

    print_color((str_c("Output is standarized parameter estimates", "\n\n")), color = "violet")
    return(output)
}

