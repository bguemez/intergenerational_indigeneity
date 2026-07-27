


		
		clear 
		cd "C:\Users\braul\OneDrive - Duke University\Papers\intergenmob_ind_proder"
		* Open db 
		use "data\intergenmob_ind.dta", clear


		** Eliminate missing values 
		
		egen miss=rmiss(langp  ita_colorstd educ_dstd assets_dstd perindstd sex age indi  mother_ind father_ind )
		keep if miss==0
			** Just 1 missing value 

		
	
		* Tables *
 		gen female = sex ==2
			* Table 1 *

			summ indigenar mestizar atleastone_ind langund atleastone_speak perindstd ita_colorstd indi  assets_dstd  educ_dstd  age  female  [aw=facinp]
			
		
		
			* Table 2
			tab indigenar atleastone_ind [aw=facinp], cell nof
			
			* Table 3 
			
			egen combs = group(indigenar blancar negrar mestizar)
			tab combs [aw=facinp], sort 
			
	 gen multir = ""
			replace multir = "Only Mestizo" if combs == 2
			replace multir = "None" if combs == 1
			replace multir = "Only Indigenous" if combs == 9
			replace multir = "Indigenous and Mestizo" if combs == 10
			replace multir = "Only White" if combs == 5
			replace multir = "White and Mestizo" if combs == 6
			replace multir = "Other combinations" if multir==""

			tab multir [aw=facinp], sort
			
			* Table 4 
			
			tab intergen_ind if atleastone_ind==1 [aw=facinp]
			tab intergen_ind if atleastone_ind==0 [aw=facinp]
			
			* Table 5
			table intergen_ind if atleastone_ind==1 [aw=facinp], stat(mean both_ind langund indi perindstd ita_colorstd educ_dstd assets_dstd)
			
			table intergen_ind if atleastone_ind==0 [aw=facinp], stat(mean both_mes langund indi perindstd ita_colorstd educ_dstd assets_dstd)
				
				
				* Models *
		

		
	** model 1: at least one indigenous parent 
	
	mlogit intergen_1 ib4.langp  ita_colorstd educ_dstd assets_dstd perindstd i.sex age   i.indi i.both_ind i.region [pw=facinp], base(6)
	est store intergen1 
	esttab intergen1 using "tables and figures\results_model1.csv", se replace   b(%5.3f)
	
	
				** Margeffects for F3
	 margins, dydx(*) atmeans post
	  
	 
	  
 	estimates store mfx2
	parmest, norestore
	
	{
	 drop if estimate==0
 gen path = regexs(1) if regexm(parm, "([0-9]+)")
 destring path, replace 
 
 drop parm 
 
	 
	gen destination = ""
	replace destination = "Not Indigenous Not Mestizo" if path==1
	replace destination = "Only Mestizo" if path==2
	replace destination = "Only Indigenous" if path==3
	replace destination = "Indigenous and Mestizo" if path==4
 
		gen orderfacets = .
	replace orderfacets = 1 if destination== "Only Indigenous"
	replace orderfacets = 2 if destination== "Indigenous and Mestizo"
	replace orderfacets = 3 if destination== "Only Mestizo"
	replace orderfacets = 4 if destination== "Not Indigenous Not Mestizo"
 
  
	gen feature = eq 
	replace feature = "Perceived as Indigenous" if eq== "1.indi"
	replace feature = "Non-speaker, Non-speaker Parents" if eq== "1.langp"
	replace feature = "Non-speaker, Speaker Parents" if eq== "2.langp"
	replace feature = "Speaker, Non-speaker Parents" if eq== "3.langp"
	replace feature = "Female" if eq== "2.sex"
	replace feature = "Both parents are Indigenous" if eq=="1.both_ind"
	replace feature = "Ethnic Density (Std.)" if eq == "perindstd"
	replace feature = "Skin Luminosity (Std.)" if eq =="ita_colorstd"
	replace feature = "Years of Schooling (Std.)" if eq =="educ_dstd" 
	replace feature = "Economic Standing (Std.)" if eq == "assets_dstd"
	replace feature = "Age" if eq == "age"
	
	drop eq 
	rename estimate dydx
	rename stderr se 
	rename p pval 
	rename min95 min 
	rename max95 max 
	
		
	gen order =.
	replace order  = 1 if feature == "Non-speaker, Non-speaker Parents"
	replace order  = 2 if feature == "Non-speaker, Speaker Parents"
	replace order  = 3 if feature == "Speaker, Non-speaker Parents"
	replace order  = 4 if feature == "Both parents are Indigenous"
	replace order  = 5 if feature == "Ethnic Density (Std.)"
	replace order  = 6 if feature == "Perceived as Indigenous"
	replace order  = 7 if feature == "Skin Luminosity (Std.)"
	replace order  = 9 if feature == "Years of Schooling (Std.)"
	replace order  = 10 if feature == "Economic Standing (Std.)"
	replace order  = 11 if feature == "Age"
	replace order  = 12 if feature == "Female"
	
	
	
	
	gen model = "indparent"
	
	}
	
	save "data\marg_effectsm1.dta", replace
	

	
	** Model 2: no indigenous parent 
	
	
	use "data\intergenmob_ind.dta", clear
	egen miss=rmiss(langp  ita_colorstd educ_dstd assets_dstd perindstd sex age indi mother_ind father_ind )
	keep if miss==0
	
			
	mlogit intergen_2 ib4.langp  ita_colorstd educ_dstd assets_dstd perindstd i.sex age    i.indi i.both_mes i.region [pw=facinp]
	est store intergen2 
	esttab intergen2 using "tables and figures\results_model2.csv", se replace   b(%5.3f)
	
			** Margeffects for F4
	
	{
		
	 margins, dydx(*) atmeans post
	
	estimates store mfx3
	parmest, norestore
	
	
	 drop if estimate==0
 gen path = regexs(1) if regexm(parm, "([0-9]+)")
 destring path, replace 
 
 drop parm 
 
	 
	gen destination = ""
	replace destination = "Non-Indigenous" if path==1
	replace destination = "Only Indigenous" if path==2
	replace destination = "Indigenous and Mestizo" if path==3
	
	gen orderfacets = .
	replace orderfacets = 3 if destination== "Only Indigenous"
	replace orderfacets = 2 if destination== "Indigenous and Mestizo"
	replace orderfacets = 1 if destination== "Non-Indigenous"
	
	
	*replace destination = "Non-Indigenous, Non-Mestizo" if path==1
	*replace destination = "Mestizo" if path==2
	*replace destination = "Indigenous" if path==3
	*replace destination = "Indigenous and Mestizo" if path==3


	gen feature = eq 
	replace feature = "Perceived as Indigenous" if eq== "1.indi"
	replace feature = "Non-speaker, Non-speaker Parents" if eq== "1.langp"
	replace feature = "Non-speaker, Speaker Parents" if eq== "2.langp"
	replace feature = "Speaker, Non-speaker Parents" if eq== "3.langp"
	replace feature = "Female" if eq== "2.sex"
	replace feature = "Both parents are Mestizo" if eq=="1.both_mes"
	replace feature = "Ethnic Density (Std.)" if eq == "perindstd"
	replace feature = "Skin Luminosity (Std.)" if eq =="ita_colorstd"
	replace feature = "Years of Schooling (Std.)" if eq =="educ_dstd" 
	replace feature = "Economic Standing (Std.)" if eq == "assets_dstd"
	replace feature = "Age" if eq == "age"

	drop eq 
	rename estimate dydx
	rename stderr se 
	rename p pval 
	rename min95 min 
	rename max95 max 
	
	
	gen order =.
	replace order  = 1 if feature == "Non-speaker, Non-speaker Parents"
	replace order  = 2 if feature == "Non-speaker, Speaker Parents"
	replace order  = 3 if feature == "Speaker, Non-speaker Parents"
	replace order  = 4 if feature == "Both parents are Mestizo"
	replace order  = 5 if feature == "Ethnic Density (Std.)"
	replace order  = 6 if feature == "Perceived as Indigenous"
	replace order  = 7 if feature == "Skin Luminosity (Std.)"
	replace order  = 9 if feature == "Years of Schooling (Std.)"
	replace order  = 10 if feature == "Economic Standing (Std.)"
	replace order  = 11 if feature == "Age"
	replace order  = 12 if feature == "Female"

	
	
	gen model = "no_indparent"
	
	append using "data\marg_effectsm1.dta"
	
	}
	
		save "data\marg_effectsm1.dta", replace
	 
	 
	 	
		
		
		**Additional Analyses section ** 
	 
	 use "data\intergenmob_ind.dta", clear
	
	
		
				*Economic standing* 
													
		gen dif_ses = assets_d - assets_o

		gen p_ses = dif_ses if dif_ses>0
		replace p_ses = 0 if dif_ses<=0

		gen n_ses = dif_ses if dif_ses<0
		replace n_ses = 0 if dif_ses>=0
		replace n_ses = n_ses * -1
		
		
		
				*Years of Education*
		gen dif_ed = educ_d - educ_o 
		gen p_ed = dif_ed if dif_ed >0
		replace p_ed = 0 if dif_ed <=0


		gen n_ed = dif_ed if dif_ed<0
		replace n_ed = 0 if dif_ed>=0 
		replace n_ed = n_ed*-1


				*** Indigenous parents model 
		
			 
			mlogit intergen_1 ib4.langp  ita_colorstd p_ses n_ses p_ed n_ed  perindstd i.sex age   i.indi i.both_ind i.region [pw=facinp], base(6)

				** Margeffects for Figure A1 
				
		margins, dydx(*) atmeans post
		estimates store mfx3
		parmest, norestore
		
		
		{
			 drop if estimate==0
 gen path = regexs(1) if regexm(parm, "([0-9]+)")
 destring path, replace 
 
 drop parm 
 
	 
	gen destination = ""
	replace destination = "Not Indigenous Not Mestizo" if path==1
	replace destination = "Only Mestizo" if path==2
	replace destination = "Only Indigenous" if path==3
	replace destination = "Indigenous and Mestizo" if path==4
 
		gen orderfacets = .
	replace orderfacets = 1 if destination== "Only Indigenous"
	replace orderfacets = 2 if destination== "Indigenous and Mestizo"
	replace orderfacets = 3 if destination== "Only Mestizo"
	replace orderfacets = 4 if destination== "Not Indigenous Not Mestizo"
 
  
	gen feature = eq 
	replace feature = "Perceived as Indigenous" if eq== "1.indi"
	replace feature = "Non-speaker, Non-speaker Parents" if eq== "1.langp"
	replace feature = "Non-speaker, Speaker Parents" if eq== "2.langp"
	replace feature = "Speaker, Non-speaker Parents" if eq== "3.langp"
	replace feature = "Less Years of Schooling" if eq== "n_ed"
	replace feature = "More Years of Schooling" if eq=="p_ed"
	replace feature = "Higher Economic Standing" if eq=="p_ses"
	replace feature = "Lower Economic Standing" if eq=="n_ses"
	replace feature = "Perceived as Indigenous" if eq == "indi"
	

	
	drop eq 
	rename estimate dydx
	rename stderr se 
	rename p pval 
	rename min95 min 
	rename max95 max 
	
		
	gen order =.
	replace order  =  5 if feature == "Non-speaker, Non-speaker Parents"
	replace order  =  6 if feature == "Non-speaker, Speaker Parents"
	replace order  =  7 if feature == "Speaker, Non-speaker Parents"
	replace order  = 1 if feature == "More Years of Schooling"
	replace order  = 2 if feature == "Less Years of Schooling"
	replace order  = 3 if feature == "Higher Economic Standing"
	replace order  = 4 if feature == "Lower Economic Standing" 
	replace order  = 8  if feature ==  "Perceived as Indigenous"

	
	
	gen model = "ses_changes1"
	append using "C:\Users\braul\OneDrive - Duke University\Papers\intergenmob_ind_proder\data\marg_effectsm1.dta"
	
	
	
	}
	
	save "data\marg_effectsm1.dta", replace
			
	
	*** Non-Indigenous parents model 
	
	 use "data\intergenmob_ind.dta", clear
		
				*Economic standing* 
													
		gen dif_ses = assets_d - assets_o

		gen p_ses = dif_ses if dif_ses>0
		replace p_ses = 0 if dif_ses<=0

		gen n_ses = dif_ses if dif_ses<0
		replace n_ses = 0 if dif_ses>=0
		replace n_ses = n_ses * -1
		
		
		
				*Years of Education*
		gen dif_ed = educ_d - educ_o 
		gen p_ed = dif_ed if dif_ed >0
		replace p_ed = 0 if dif_ed <=0


		gen n_ed = dif_ed if dif_ed<0
		replace n_ed = 0 if dif_ed>=0 
		replace n_ed = n_ed*-1
		
		
		mlogit intergen_2 ib4.langp  ita_colorstd p_ses n_ses p_ed n_ed  perindstd i.sex age   i.indi i.both_mes i.region [pw=facinp]
			
			
			** Margeffects for Figure A2
	 	margins, dydx(*) atmeans post
	 	estimates store mfx3
		parmest, norestore
		
		{ 
			
	 drop if estimate==0
 gen path = regexs(1) if regexm(parm, "([0-9]+)")
 destring path, replace 
 
 drop parm 
 
	 
	gen destination = ""
	replace destination = "Non-Indigenous" if path==1
	replace destination = "Only Indigenous" if path==2
	replace destination = "Indigenous and Mestizo" if path==3
	
	gen orderfacets = .
	replace orderfacets = 3 if destination== "Only Indigenous"
	replace orderfacets = 2 if destination== "Indigenous and Mestizo"
	replace orderfacets = 1 if destination== "Non-Indigenous"
	
	gen feature = eq 
	replace feature = "Perceived as Indigenous" if eq== "1.indi"
	replace feature = "Non-speaker, Non-speaker Parents" if eq== "1.langp"
	replace feature = "Non-speaker, Speaker Parents" if eq== "2.langp"
	replace feature = "Speaker, Non-speaker Parents" if eq== "3.langp"
	replace feature = "Less Years of Schooling" if eq== "n_ed"
	replace feature = "More Years of Schooling" if eq=="p_ed"
	replace feature = "Higher Economic Standing" if eq=="p_ses"
	replace feature = "Lower Economic Standing" if eq=="n_ses"
	replace feature = "Perceived as Indigenous" if eq == "indi"
	

	
	drop eq 
	rename estimate dydx
	rename stderr se 
	rename p pval 
	rename min95 min 
	rename max95 max 
	
		
	gen order =.
	replace order  =  5 if feature == "Non-speaker, Non-speaker Parents"
	replace order  =  6 if feature == "Non-speaker, Speaker Parents"
	replace order  =  7 if feature == "Speaker, Non-speaker Parents"
	replace order  = 1 if feature == "More Years of Schooling"
	replace order  = 2 if feature == "Less Years of Schooling"
	replace order  = 3 if feature == "Higher Economic Standing"
	replace order  = 4 if feature == "Lower Economic Standing" 
	replace order  = 8  if feature ==  "Perceived as Indigenous"

	
	
	gen model = "ses_changes2"
	append using "C:\Users\braul\OneDrive - Duke University\Papers\intergenmob_ind_proder\data\marg_effectsm1.dta"
	
	}
		
			save "data\marg_effectsm1.dta", replace
			
			
			
		
	*** Models without ind appearance
	
	
	* Open db 
				
		use "data\intergenmob_ind.dta", clear


		** Eliminate missing values 
		
		egen miss=rmiss(langp  ita_colorstd educ_dstd assets_dstd perindstd sex age indi  mother_ind father_ind )
		keep if miss==0
	
	
	
	
	mlogit intergen_1 ib4.langp  ita_colorstd educ_dstd assets_dstd perindstd i.sex age  i.both_ind i.region [pw=facinp], base(6)
	est store intergen1 
	
	 margins, dydx(*) atmeans post
	  
	 
	  
 	estimates store mfx2
	parmest, norestore
	
	{
	 drop if estimate==0
 gen path = regexs(1) if regexm(parm, "([0-9]+)")
 destring path, replace 
 
 drop parm 
 
	 
	gen destination = ""
	replace destination = "Not Indigenous Not Mestizo" if path==1
	replace destination = "Only Mestizo" if path==2
	replace destination = "Only Indigenous" if path==3
	replace destination = "Indigenous and Mestizo" if path==4
 
		gen orderfacets = .
	replace orderfacets = 1 if destination== "Only Indigenous"
	replace orderfacets = 2 if destination== "Indigenous and Mestizo"
	replace orderfacets = 3 if destination== "Only Mestizo"
	replace orderfacets = 4 if destination== "Not Indigenous Not Mestizo"
 
  
	gen feature = eq 
	replace feature = "Perceived as Indigenous" if eq== "1.indi"
	replace feature = "Non-speaker, Non-speaker Parents" if eq== "1.langp"
	replace feature = "Non-speaker, Speaker Parents" if eq== "2.langp"
	replace feature = "Speaker, Non-speaker Parents" if eq== "3.langp"
	replace feature = "Female" if eq== "2.sex"
	replace feature = "Both parents are Indigenous" if eq=="1.both_ind"
	replace feature = "Ethnic Density (Std.)" if eq == "perindstd"
	replace feature = "Skin Luminosity (Std.)" if eq =="ita_colorstd"
	replace feature = "Perceived Discrimination" if eq =="dum_disc1"
	replace feature = "Years of Schooling (Std.)" if eq =="educ_dstd" 
	replace feature = "Economic Standing (Std.)" if eq == "assets_dstd"
	replace feature = "Age" if eq == "age"
	
	drop eq 
	rename estimate dydx
	rename stderr se 
	rename p pval 
	rename min95 min 
	rename max95 max 
	
		
	gen order =.
	replace order  = 1 if feature == "Non-speaker, Non-speaker Parents"
	replace order  = 2 if feature == "Non-speaker, Speaker Parents"
	replace order  = 3 if feature == "Speaker, Non-speaker Parents"
	replace order  = 4 if feature == "Both parents are Indigenous"
	replace order  = 5 if feature == "Ethnic Density (Std.)"
	replace order  = 6 if feature == "Perceived as Indigenous"
	replace order  = 7 if feature == "Skin Luminosity (Std.)"
	replace order  = 8 if feature == "Perceived Discrimination"
	replace order  = 9 if feature == "Years of Schooling (Std.)"
	replace order  = 10 if feature == "Economic Standing (Std.)"
	replace order  = 11 if feature == "Age"
	replace order  = 12 if feature == "Female"
	
	
	
	
	gen model = "indparent_RC"
	
	}
	
	save "data\RCmarg_effectsm1.dta", replace
	

	
	** Model 2: no indigenous parent 
	
	
	use "data\intergenmob_ind.dta", clear
	egen miss=rmiss(langp  ita_colorstd educ_dstd assets_dstd perindstd sex age indi  mother_ind father_ind )
	keep if miss==0
	
			
	mlogit intergen_2 ib4.langp  ita_colorstd educ_dstd assets_dstd perindstd i.sex age  i.both_mes i.region [pw=facinp]

	
	
	{
		
	 margins, dydx(*) atmeans post
	
	estimates store mfx3
	parmest, norestore
	
	
	 drop if estimate==0
 gen path = regexs(1) if regexm(parm, "([0-9]+)")
 destring path, replace 
 
 drop parm 
 
	 
	gen destination = ""
	replace destination = "Non-Indigenous" if path==1
	replace destination = "Only Indigenous" if path==2
	replace destination = "Indigenous and Mestizo" if path==3
	
	gen orderfacets = .
	replace orderfacets = 3 if destination== "Only Indigenous"
	replace orderfacets = 2 if destination== "Indigenous and Mestizo"
	replace orderfacets = 1 if destination== "Non-Indigenous"
	
	
	*replace destination = "Non-Indigenous, Non-Mestizo" if path==1
	*replace destination = "Mestizo" if path==2
	*replace destination = "Indigenous" if path==3
	*replace destination = "Indigenous and Mestizo" if path==3


	gen feature = eq 
	replace feature = "Perceived as Indigenous" if eq== "1.indi"
	replace feature = "Non-speaker, Non-speaker Parents" if eq== "1.langp"
	replace feature = "Non-speaker, Speaker Parents" if eq== "2.langp"
	replace feature = "Speaker, Non-speaker Parents" if eq== "3.langp"
	replace feature = "Female" if eq== "2.sex"
	replace feature = "Both parents are Mestizo" if eq=="1.both_mes"
	replace feature = "Ethnic Density (Std.)" if eq == "perindstd"
	replace feature = "Skin Luminosity (Std.)" if eq =="ita_colorstd"
	replace feature = "Perceived Discrimination" if eq =="dum_disc1"
	replace feature = "Years of Schooling (Std.)" if eq =="educ_dstd" 
	replace feature = "Economic Standing (Std.)" if eq == "assets_dstd"
	replace feature = "Age" if eq == "age"

	drop eq 
	rename estimate dydx
	rename stderr se 
	rename p pval 
	rename min95 min 
	rename max95 max 
	
	
	gen order =.
	replace order  = 1 if feature == "Non-speaker, Non-speaker Parents"
	replace order  = 2 if feature == "Non-speaker, Speaker Parents"
	replace order  = 3 if feature == "Speaker, Non-speaker Parents"
	replace order  = 4 if feature == "Both parents are Mestizo"
	replace order  = 5 if feature == "Ethnic Density (Std.)"
	replace order  = 6 if feature == "Perceived as Indigenous"
	replace order  = 7 if feature == "Skin Luminosity (Std.)"
	replace order  = 8 if feature == "Perceived Discrimination"
	replace order  = 9 if feature == "Years of Schooling (Std.)"
	replace order  = 10 if feature == "Economic Standing (Std.)"
	replace order  = 11 if feature == "Age"
	replace order  = 12 if feature == "Female"

	
	
	gen model = "no_indparent_RC"
	
	append using "C:\Users\braul\OneDrive - Duke University\Papers\intergenmob_ind_proder\data\RCmarg_effectsm1.dta"
	
	}
	
		save "data\RCmarg_effectsm1.dta", replace
			
	