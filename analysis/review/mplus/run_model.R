library(MplusAutomation)


runModels("review/mplus/resid_le.inp")
runModels("review/mplus/resid_emo.inp")
runModels("review/mplus/resid_health.inp")

test_LL_diff = function(m1, m2){
    ll1 = m1$summaries$LL
    c1 = m1$summaries$LLCorrectionFactor
    p1 = m1$summaries$Parameters
    ll2 = m2$summaries$LL
    c2 = m2$summaries$LLCorrectionFactor
    p2 = m2$summaries$Parameters
    
    cd = (ll1 * c1 - ll2 * c2) / (p1 - p2)
    TRd = -2 * (ll1 - ll2) / cd
    p_value = 1 - pchisq(TRd, df = abs(p1 - p2))
    return(list(TRd = TRd, p_value = p_value))
}

original_resid_le_out = readModels("analysis/sp9-ricpm_change/out/resid_le.out")
original_resid_le_out$summaries$LL
constrained_resid_le_out = readModels("review/mplus/resid_le.out")
constrained_resid_le_out$summaries$LL

test_LL_diff(original_resid_le_out, constrained_resid_le_out)


original_resid_emo_out = readModels("analysis/sp9-ricpm_change/out/resid_emo.out")
constrained_resid_emo_out = readModels("review/mplus/resid_emo.out")

test_LL_diff(original_resid_emo_out, constrained_resid_emo_out)

original_resid_health_out = readModels("analysis/sp9-ricpm_change/out/resid_health.out")
constrained_resid_health_out = readModels("review/mplus/resid_health.out")

test_LL_diff(original_resid_health_out, constrained_resid_health_out)
