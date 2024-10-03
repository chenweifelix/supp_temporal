F_LGM_VAR_TAB = function(var){
    
    if (!require("insight")) install.packages("insight")

    path_root = "analysis/sp6-lgm_each_var/"
    str_out_path = str_c("src/mplus/", var, ".out")
    mod = readModels(str_c(path_root, str_out_path))
    out = export_table(mod$parameters$stdyx.standardized) 

    print_color((str_c("Output is standarized parameter estimates", "\n\n")), color = "violet")
    return(out)
}

