RSCRIPT_PATH="/Library/Frameworks/R.framework/Resources/bin/Rscript" # Change to your Rscript path if necessary

echo " "
echo "Running base model..."
model_base_path="sp2-ricpm_base/src"
for script in "$model_base_path"/*.R; do
  echo "Running $script"
  "$RSCRIPT_PATH" --vanilla "$script" > /dev/null 2>&1
done

echo " "
echo "Running analyses for the between-person model..."
model_between_path="sp2-ricpm_between/src"
for script in "$model_between_path"/*.R; do
  echo "Running $script"
  "$RSCRIPT_PATH" --vanilla "$script" > /dev/null 2>&1
done

model_within_path="sp2-ricpm_within/src"
echo " "
echo "Running analyses for the within-person model..."
for script in "$model_within_path"/*.R; do
  echo "Running $script"
  "$RSCRIPT_PATH" --vanilla "$script" > /dev/null 2>&1
done

echo " "
echo "Compiling descriptive table and figures..."
descriptive_path="sp3-org_results/src"
for script in "$descriptive_path"/*.R; do
  echo "Running $script"
  "$RSCRIPT_PATH" --vanilla "$script" > /dev/null 2>&1
done

