library(MplusAutomation)

folder_mplus = "analysis/review/m_invar/common_set/mplus"

# Run the model
runModels(
  target = folder_mplus,
  recursive = FALSE,
  replaceOutfile = "always",
  quiet = FALSE
)

config_mod = readModels(file.path(folder_mplus, "config.out"))
loadings_mod = readModels(file.path(folder_mplus, "loadings.out"))
partial_loadings_mod = readModels(file.path(folder_mplus, "partial_loadings.out"))

attr(config_mod, "name")
config_mod$summaries
