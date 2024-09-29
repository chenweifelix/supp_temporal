documentation: analysis 
	R -e "rmarkdown::render('documentation.rmd')"
	echo "Done with rendering records"

analysis: clean_others 2012_2020_clean

clean_others:
	R < "analysis/sp1-clean/src/1.1-psfd_clean_other_years.R" -s -q > temp.Rout
	echo "Cleaning other data"


2012_2020_clean: 
	echo "Cleaning 2012 and 2020 data"
	R < "analysis/sp1-clean/src/1.1-psfd_clean.R" -s -q > temp.Rout

	echo "Getting descriptives"
	R < "analysis/sp2-desc/src/2-2012_desc.R" -s -q > temp.Rout
	R < "analysis/sp2-desc/src/2-2020_desc.R" -s -q > temp.Rout
	
	echo "Getting desc stat and iv trends for 2012"
	R < "analysis/sp3-stat_2012_cross_sec/src/3.1-2012_freq_iv_trends.R" -s -q > temp.Rout
	
	echo "Getting dv trends for 2012"
	R < "analysis/sp3-stat_2012_cross_sec/src/3.1-2012_dv_trends.R" -s -q > temp.Rout
	
	rm temp.Rout



	
