2012_clean: 
	echo "Cleaning 2012 and 2020 data"
	Rscript "analysis/sp1-clean/src/1.1-psfd_clean.R"	
	echo "Getting descriptives"
	Rscript "analysis/sp2-desc/src/2-2012_desc.R"
	Rscript "analysis/sp2-desc/src/2-2020_desc.R"
	echo "Getting desc stat and iv trends for 2012"
	Rscript "analysis/sp3-stat_2012_cross_sec/src/3.1-2012_freq_iv_trends.R"
	echo "Getting dv trends for 2012"
	Rscript "analysis/sp3-stat_2012_cross_sec/src/3.1-2012_dv_trends.R"
	echo "Getting desc stat and iv trends for 2020"


	
