# Run mplus in the project directory

for src in analysis/sp9-ricpm_base/src/*.R
    do Rscript "$src"
done

for src in analysis/sp9-ricpm_change/src/*.R
    do Rscript "$src"
done

# for src in analysis/sp9-ricpm_obs/src/*.R
#     do Rscript "$src"
# done

for src in analysis/sp9-ricpm_ri/src/*.R
    do Rscript "$src"
done