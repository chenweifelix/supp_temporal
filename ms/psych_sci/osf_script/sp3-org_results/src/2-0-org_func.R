# Function Extracting results -----
func_mark_p = function(tab){
    out = tab %>%
        mutate(across(everything(), \(x) ifelse(check.numeric(x), as.numeric(x), x)))%>% 
        mutate(sig = 
            ifelse(pval >= .10, " ", 
            ifelse(pval < .10 & pval >= .05, "†", 
            ifelse(pval < .05 & pval >= .01, "*", 
            ifelse(pval < .01 & pval >= .001, "**", 
            ifelse(pval < .001, "***", "NA")))))) 
    return(out)
}

func_extract_para = function(mod_out, standardize = T){    
    tab_para = mod_out$parameters
    if (standardize){
        tab_para_p = tab_para$stdyx.standardized
    }else{
        tab_para_p = tab_para$unstandardized
    }
    tab_para_p = func_mark_p(tab_para_p)
    return(tab_para_p)
}
