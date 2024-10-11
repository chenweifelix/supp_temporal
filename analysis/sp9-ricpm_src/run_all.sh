# Run in the "analysis" directory
for src in analysis/sp9-ricpm_change/src/*.R; do
    if [[ "$src" != *age* ]]; then
        Rscript "$src"
    fi
done

