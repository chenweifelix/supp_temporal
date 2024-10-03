F_LGM_VAR = function(data, var, wave = 5){

    if (!require("tidyverse")) install.packages("tidyverse")
    if (!require("MplusAutomation")) install.packages("MplusAutomation")

    str_title = str_c("lgm_",var)
    str_mod = read_lines("./analysis/sp6-lgm_each_var/src/mplus/mod_temp.txt") 
    wave = str_c("t", wave)
    index_last = match(str_mod[str_detect(str_mod, wave)], str_mod)
    str_mod = str_mod[1:index_last]
    str_mod = str_mod %>% str_c(collapse = "\n")
    str_mod = str_replace_all(str_mod, "x", var)
    str_output = "stdyx"
    
    str_inp_path = str_c("./analysis/sp6-lgm_each_var/src/mplus/", var, ".inp")
    str_out_path = str_replace(str_inp_path, ".inp", ".out")

    lgm_gra_obj = 
        mplusObject(
            rdata = data, 
            TITLE = str_title, 
            MODEL = str_mod,
            OUTPUT = str_output)

    lgm_gra_fit = mplusModeler(lgm_gra_obj,
                modelout = str_inp_path, 
                writeData = "always", 
                hashfilename = F,
                run = 1)

    mod_out = readModels(str_out_path) 

    insight::print_color((str_c("Output file: " , str_out_path, "\n")), color = "cyan")
    return(mod_out)

}
