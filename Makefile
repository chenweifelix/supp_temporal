2012_clean: 
	echo "Cleaning 2012 and 2020 data"
	Rscript "analysis/sp1-clean/src/1.1-psfd_clean.R"	
	echo "Getting desc stat for 2012"
	Rscript "analysis/sp2-desc/src/1.2-2012_desc.R"
	
