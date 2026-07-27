





		** Other Robustness Checks ** 
		
			
		clear 
		cd "C:\Users\braul\OneDrive - Duke University\Papers\intergenmob_ind_proder"
		* Open db 
		use "data\intergenmob_ind.dta", clear
	
		
		*** Var with different parents ethnicity (Footnote 7) 
		
	mlogit intergen_1 ib4.langp  ita_colorstd educ_dstd assets_dstd perindstd i.sex age  i.indi i.p0503 i.p0603 [pw=facinp], base(6)
	margins, dydx(*) atmeans post
 	estimates store rc_mfx2
	parmest, norestore
	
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
	

	gen model = "multiple_parent"
	
	
	save "data\RC_marg_effectsm1.dta", replace
	
	
	** Replicating analysis with a different measure of parental indigeneity

	



		** Speakers 

		
		clear 
		cd "C:\Users\braul\OneDrive - Duke University\Papers\intergenmob_ind_proder"
		* Open db 
		use "data\intergenmob_ind.dta", clear


		** Eliminate missing values 
		
		egen miss=rmiss(langp  ita_colorstd educ_dstd assets_dstd perindstd sex age indi  mother_ind father_ind )
		keep if miss==0

	
	
	
	egen outcomes = group(indigenar mestizar)
		
		drop both_ind 
		gen  both_ind = mother_sp==1 & father_sp==1
	
	
	mlogit outcomes ib1.lang ita_colorstd educ_dstd assets_dstd perindstd i.sex age   i.indi i.both_ind i.region if atleastone_speak==1 [pw=facinp]

		 margins, dydx(*) atmeans post
		 	 
		   
 	estimates store rc_1 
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
	replace feature = "Non-speaker" if eq== "0.lang"
	replace feature = "Female" if eq== "2.sex"
	replace feature = "Both parents speak" if eq=="1.both_ind"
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
	replace order  = 1 if feature == "Non-speaker"
	replace order  = 4 if feature == "Both parents speak"
	replace order  = 5 if feature == "Ethnic Density (Std.)"
	replace order  = 6 if feature == "Perceived as Indigenous"
	replace order  = 7 if feature == "Skin Luminosity (Std.)"
	replace order  = 9 if feature == "Years of Schooling (Std.)"
	replace order  = 10 if feature == "Economic Standing (Std.)"
	replace order  = 11 if feature == "Age"
	replace order  = 12 if feature == "Female"
	
	
	
	
	gen model = "indparent"
	
	}
	
	
	save "data\marg_effectsrc1.dta", replace
	
	
	
	** Non-speakers 
	
		
		clear 
		cd "C:\Users\braul\OneDrive - Duke University\Papers\intergenmob_ind_proder"
		* Open db 
		use "data\intergenmob_ind.dta", clear


		** Eliminate missing values 
		
		egen miss=rmiss(langp  ita_colorstd educ_dstd assets_dstd perindstd sex age indi  mother_ind father_ind )
		keep if miss==0

	egen outcomes = group(indigenar mestizar)
	recode outcomes (1=2)
	 
		drop both_mes 
		gen  both_mes = mother_sp==0 & father_sp==0
		
		
		mlogit outcomes ib1.lang ita_colorstd educ_dstd assets_dstd perindstd i.sex age   i.indi i.region if atleastone_speak==0 [pw=facinp]
	
			 margins, dydx(*) atmeans post
		 	 
		   
 	estimates store rc_2 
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
	replace orderfacets = 1 if destination== "Non-Indigenous"
	replace orderfacets = 2 if destination== "Indigenous and Mestizo"
	replace orderfacets = 3 if destination== "Only Indigenous"
 
  
	gen feature = eq 
	replace feature = "Perceived as Indigenous" if eq== "1.indi"
	replace feature = "Non-speaker" if eq== "0.lang"
	replace feature = "Female" if eq== "2.sex"
	replace feature = "Both parents are NonSpeakers" if eq=="1.both_mes"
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
	replace order  = 1 if feature == "Non-speaker"
	replace order  = 4 if feature == "Both parents are NonSpeakers"
	replace order  = 5 if feature == "Ethnic Density (Std.)"
	replace order  = 6 if feature == "Perceived as Indigenous"
	replace order  = 7 if feature == "Skin Luminosity (Std.)"
	replace order  = 8 if feature == "Perceived Discrimination"
	replace order  = 9 if feature == "Years of Schooling (Std.)"
	replace order  = 10 if feature == "Economic Standing (Std.)"
	replace order  = 11 if feature == "Age"
	replace order  = 12 if feature == "Female"
	
	
	
	
	gen model = "nonindparent"
	
	}
	
	
	save "data\marg_effectsrc2.dta", replace
	
	
	
	
	
	

	 
	
	** ind/non ind models
	
	** This RC comes from this Reviewer comment: . In particular, I'm surprised by the limited predictive power of education and economic standing in most models predicting identification choices, given the literature's emphasis on class as a key component of Indigenous identification. My concern is that this may be due to reduced power from subsetting the sample. It could also stem from the model specification, which includes both years of education and economic standing simultaneously. This is tricky because education is typically treated as a predictor of economic standing. Thus, the models may be conditioning on a mediator, which is problematic. Moreover, education and economic standing are likely to be highly collinear, which could further weaken their estimated effects.
	
	clear 
	cd "C:\Users\braul\OneDrive - Duke University\Papers\intergenmob_ind_proder"
	
	use "data\intergenmob_ind.dta", clear
	egen miss=rmiss(langp  ita_colorstd educ_dstd assets_dstd perindstd sex age indi mother_ind father_ind )
	keep if miss==0
	
	
	** In this model, I see ind selfid by those who had at least one indigenouos parent. 
	logit indigenar ib4.langp  ita_colorstd educ_dstd assets_dstd perindstd i.sex age  i.both_ind indi i.region if atleastone_ind==1  [pw=facinp] 
	*Theres no effect of SES or EDUC on ind selfid
	
	 ** See if the effect of each of these independently affect indigenar 
	 logit indigenar ib4.langp  ita_colorstd assets_dstd perindstd i.sex age  i.both_ind indi i.region if atleastone_ind==1  [pw=facinp]
	 *Theres no effect of SES on ind selfid
	 logit indigenar ib4.langp  ita_colorstd educ_dstd perindstd i.sex age  i.both_ind indi i.region if atleastone_ind==1  [pw=facinp]
	 *Theres no effect of EDU on ind selfid 
	
	
	** In this model, I see ind selfid by those who did not have at least one indigenouos parent. 
	logit indigenar ib4.langp  ita_colorstd educ_dstd assets_dstd perindstd i.sex age  i.both_mes indi i.region if atleastone_ind==0  [pw=facinp] 
	*Theres no effect of SES or EDUC on ind selfid
	
	 ** See if the effect of each of these independently affect indigenar 
	 logit indigenar ib4.langp  ita_colorstd assets_dstd perindstd i.sex age  i.both_mes indi i.region if atleastone_ind==0  [pw=facinp]
	 *Theres no effect of SES on ind selfid
	 logit indigenar ib4.langp  ita_colorstd educ_dstd perindstd i.sex age  i.both_mes indi i.region if atleastone_ind==0  [pw=facinp]
	 *Theres no effect of EDU on ind selfid 
	
	
	
	
	
	
	
	
	