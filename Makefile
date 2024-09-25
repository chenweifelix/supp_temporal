2012_clean: 
	echo "Cleaning 2012 and 2020 data"
	Rscript "analysis/sp1-clean/src/1.1-psfd_clean.R"	
	echo "Getting desc stat and iv trends for 2012"
	Rscript "analysis/sp2-desc/src/3.1-2012_freq_iv_trends.R"
	echo "Getting dv trends for 2012"
	Rscript "analysis/sp2-desc/src/3.1-2012_dv_trends.R"

	
