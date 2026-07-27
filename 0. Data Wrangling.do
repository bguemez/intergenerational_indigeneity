


		clear 
		cd "C:\Users\braul\OneDrive - Duke University\Papers\intergenmob_ind_proder"
	
		** Open the Raw data set 
		use "data\BD 20 jul.dta", clear 


	
	* A) Ethnoracial variables
	
	* racial/ethnic group, interviewer
	
		gen    groupi = p0101
		gen mestiza_i = groupi==4
		gen indi = groupi==1
		gen blanc_i = groupi==3
		
		
	* colorimeter variables
	
		* skin tone back of hand Lab space
		
			gen l_back=l_labd
			gen a_back=a_labd
			gen b_back=b_labd
		
		* skin tone wrist Lab space
		
			gen l_wrist=l_labm
			gen a_wrist=a_labm
			gen b_wrist=b_labm
		
			label var l_wrist "Colorimeter L in wrist" 
			label var a_wrist "Colorimeter a in wrist" 
			label var b_wrist "Colorimeter b in wrist"
			label var l_back "Colorimeter L in back of hand" 
			label var a_back "Colorimeter a in back of hand" 
			label var b_back "Colorimeter b in back of hand"
	
		
		** Wrist and back of hand measure 
				
		*** average skin tone lab (following telles' suggestion)	
			
			egen lmean=rmean(l_back l_wrist)
			summ lmean [aw=facinp]
			gen mean=r(mean)
			gen sd=r(sd)
			gen lmeanstd=(lmean-mean)/sd
			drop mean sd

			egen amean=rmean(a_back a_wrist)
			summ amean [aw=facinp]
			gen mean=r(mean)
			gen sd=r(sd)
			gen ameanstd=(amean-mean)/sd
			drop mean sd

			egen bmean=rmean(b_back b_wrist)
			summ bmean [aw=facinp]
			gen mean=r(mean)
			gen sd=r(sd)
			gen bmeanstd=(bmean-mean)/sd
			drop mean sd

		
		
			* Final ITA Measure 
			
			gen ita_color=(atan((lmean-50)/bmean))*(180/3.14159265358979)
			summ ita_color [aw=facinp]
			gen mean=r(mean)
			gen sd=r(sd)
			gen ita_colorstd=(ita_color-mean)/sd
			drop mean sd
			
			** ita2
			
			summ ita_colorstd [aw=facinp]
			gen min = r(min)
			gen max = r(max)
			gen ita2 =( ita_colorstd- min)/(max - min)
			drop min max 
			
	
		
		
	* Indigenous language
	

		** Language
 tab p0304 // close, language 
 gen lang = p0304==1
 tab p0305 // close, understand 
 gen und = p0305==1
 
 gen langund  = lang==1 | und==1
		
		
	* self-adscription in different groups (1=yes)
	
		gen indigenar=p0303a1==1
		gen blancar=p0303a3==1
		gen mestizar=p0303a4==1
		gen negrar =  p0303a2 == 1
		gen otrar = p0303a5 == 1 		
	gen ningunar = indigenar==0 & blancar==0 & mestizar==0 & negrar==0 & otrar==0
		
			
			
		* Father
		tab p0503 p0504 //ascription & language
		gen father_ind = p0503==1 
		gen father_sp = p0504==1 

		gen father_mes = p0503==4 & father_ind==0 
		


		* Mother
		tab p0603 p0604 //ascription & language

		gen mother_ind = p0603==1 
		gen mother_sp = p0604==1 
	 
		 gen mother_mes = p0603==4    

		   
		
		** Language parents 
		   gen atleastone_speak = mother_sp==1 | father_sp==1

		   egen langp = group(langund atleastone_speak)
		   lab def langp 1 "non-speaker" 2 "non-speak, parent-speaker" 3 "speaker, withoutparents" 4"speaker, w parents"
			lab val langp langp 


	** Merge municipalities % of indigenous self/classification  
	destring mun, replace 
		sort mun
		** These data is taken from the 2020 Census 
		merge mun using "data\mun2020.dta"  
		drop if _merge==2
		drop _merge 
		
			
			
			
			**** B) Socioeconomic and Sociodemographic 
		
		
		
* Household Assets Index
		
		* vehículos
		
			recode p1401* (1=1)(2=0)(*=.)
			rename p1401a camioneta
			rename p1401b van
			rename p1401c auto
			rename p1401d camion
			egen autos=rsum(camioneta van auto)
		
		* bienes raíces
		
			recode p1402 p1403a p1403b p1403c p1403d (2=0)
			rename p1402 casa
			rename p1403a otra_casa
			rename p1403b local
			rename p1403c tierras
			rename p1403d terreno
			
			replace tierras=1 if tipo=="U"

			egen raices=rsum(casa otra_casa local terreno)
			
		* bancarizacion/credito
		
			recode p1404* (2=0)
			rename p1404a banco
			rename p1404b tarjeta_credito
			rename p1404c tarjeta_tienda

			egen banca=rsum(banco tarjeta_credito tarjeta_tienda)
			
		* servicio domestico
			recode p1405 2=0
			rename p1405 servdom
			
		* focos
			rename p1406 focos
			
		* activos de la vivienda
		
			recode p140701-p140717 (2=0)
			rename p140701 telefono
			rename p140702 cable
			rename p140703 internet
			rename p140704 DVD
			rename p140705 licuadora
			rename p140706 tostador
			rename p140707 microondas
			rename p140708 refri
			rename p140709 estufa 
			rename p140710 lavadora
			rename p140711 plancha
			rename p140712 coser
			rename p140713 ventilador
			rename p140714 play
			rename p140715 tableta
			rename p140716 pc
			rename p140717 impresora			
			
		* factorial
		
			global SES3 autos camion tierras raices banca servdom focos telefono cable internet DVD licuadora tostador microondas 			refri estufa lavadora plancha coser ventilador play tableta pc impresora 
			
			
			tempfile mydata
			save `mydata'

			collapse (mean) $SES3 [fw=facinp]
			mkmat $SES3, matrix(fa_m)
			use `mydata', clear

			collapse (sd) $SES3 [fw=facinp]
			mkmat $SES3, matrix(fa_s)
			use `mydata', clear

			polychoric $SES3 [fw=facinp]
			scalar fa_N = r(N)
			matrix fa_r = r(R)

			pcamat fa_r, n(`=fa_N') means(fa_m) sds(fa_s) factors(3)
			rotate, promax
			predict pca1 pca2 pca3
			
			gen assets_d=(pca1*0.2914)+(pca2* 0.2004)+(pca3*0.0962)
		
			summ assets_d [aw=facinp]
			local mean=r(mean)
			local sd=r(sd)
			replace assets_d = (assets_d-`mean')/`sd'

				summ assets_d [aw=facinp]
				gen mean=r(mean)
				gen sd=r(sd)
				gen assets_dstd=(assets_d-mean)/sd
				drop mean sd

		
		* As percentile
	
			xtile assets_dp=assets_d [aw=facinp], nq(100)
	
	
	label var assets_d "Assts Index destination"
	label var assets_dp "Assets Index destination (percentile)"
		
* Years of education respondent
 
                        gen educ_d=-1
                        replace educ_d=0 if p0204_nivel==1
                        replace educ_d=1 if p0204_nivel==2
						replace educ_d=p0204_grado if p0204_nivel==3
						replace educ_d=p0204_grado+6 if p0204_nivel==4
                        replace educ_d=p0204_grado+9 if p0204_nivel==5
						replace educ_d=p0204_grado+9 if p0204_nivel==6
						replace educ_d=p0204_grado+6 if p0204_nivel==7
						replace educ_d=p0204_grado+9 if p0204_nivel==8
						replace educ_d=p0204_grado+12 if p0204_nivel==9
						replace educ_d=p0204_grado+12 if p0204_nivel==10
						replace educ_d=p0204_grado+12 if p0204_nivel==11
						replace educ_d=p0204_grado+14 if p0204_nivel==12
						replace educ_d=p0204_grado+16 if p0204_nivel==13
		
	* standardized
		
			summ educ_d [aw=facinp]
			local mean=r(mean)
			local sd=r(sd)
			gen educ_dstd = (educ_d-`mean')/`sd'
	
	* as percentile				
						
			xtile educ_dp=educ_d [aw=facinp], nq(100)
					
		label var educ_d "Years of Education"
		label var educ_dstd "Yearse of education standardized"
		label var educ_dp "Years of education as percentiles"
		
		
			
** Origins

		
			
			* hacinamiento 
			
			recode p0404 (0=.)(20/max=20)
			recode p0406 0=.
			gen hacina=p0404/p0406
			
			
			* activos
			
			recode p0407a-p0407j (2=0)(9=0)
			replace p0407d=0 if p0407c==0
			replace p0407e=0 if p0407c==0
			replace p0407f=0 if p0407c==0
			replace p0407g=0 if p0407c==0
			replace p0407h=0 if p0407c==0
			replace p0407i=0 if p0407c==0
			replace p0407j=0 if p0407c==0
			
			* Assets index family of origin
			
			global SES3 hacina p0407a p0407b p0407d p0407e p0407f p0407g p0407h p0407i p0407j 
			
			
			tempfile mydata
			save `mydata'

			collapse (mean) $SES3 [fw=facinp]
			mkmat $SES3, matrix(fa_m)
			use `mydata', clear

			collapse (sd) $SES3 [fw=facinp]
			mkmat $SES3, matrix(fa_s)
			use `mydata', clear

			polychoric $SES3 [fw=facinp]
			scalar fa_N = r(N)
			matrix fa_r = r(R)

			pcamat fa_r, n(`=fa_N') means(fa_m) sds(fa_s) factors(2)
			rotate, promax
			predict f1 f2 
			
			gen assets_o=(f1*0.6668)+(f2* 0.1114)
		
			summ assets_o [aw=facinp]
			local mean=r(mean)
			local sd=r(sd)
			replace assets_o = (assets_o-`mean')/`sd'				
	
	* Years of schooling main family provider
			
			* escolaridad del padre
			
			gen escp=-1
			replace escp=0 if p0505_n==1
			replace escp=1 if p0505_n==2
			replace escp=p0505_g if p0505_n==3
			
			replace escp=p0505_g+6 if p0505_n==4
			replace escp=p0505_g+6 if p0505_n==7
			
			replace escp=p0505_g+9 if p0505_n==5
			replace escp=p0505_g+9 if p0505_n==6
			replace escp=p0505_g+9 if p0505_n==8
			
			replace escp=p0505_g+12 if p0505_n==9
			replace escp=p0505_g+12 if p0505_n==10
			replace escp=p0505_g+12 if p0505_n==11
			
			replace escp=p0505_g+16 if p0505_n==12
			replace escp=p0505_g+16 if p0505_n==13
			
			recode escp (18/max=18)
			
			replace escp=. if p0505_n==99
			
			* escolaridad de la madre
			
			gen escm=-1
			replace escm=0 if p0605_n==1
			replace escm=1 if p0605_n==2
			replace escm=p0605_g if p0605_n==3
			
			replace escm=p0605_g+6 if p0605_n==4
			replace escm=p0605_g+6 if p0605_n==7
			
			replace escm=p0605_g+9 if p0605_n==5
			replace escm=p0605_g+9 if p0605_n==6
			replace escm=p0605_g+9 if p0605_n==8
			
			replace escm=p0605_g+12 if p0605_n==9
			replace escm=p0605_g+12 if p0605_n==10
			replace escm=p0605_g+12 if p0605_n==11
			
			replace escm=p0605_g+16 if p0605_n==12
			replace escm=p0605_g+16 if p0605_n==13
			
			recode escm (18/max=18)
			
			replace escm=. if p0605_n==99

			* escolaridad de principa proveedor(a)

			gen esc3er=-1
			replace esc3er=0 if p0706_n==1
			replace esc3er=1 if p0706_n==2
			replace esc3er=p0706_g if p0706_n==3
			
			replace esc3er=p0706_g+6 if p0706_n==4
			replace esc3er=p0706_g+6 if p0706_n==7
			
			replace esc3er=p0706_g+9 if p0706_n==5
			replace esc3er=p0706_g+9 if p0706_n==6
			replace esc3er=p0706_g+9 if p0706_n==8
			
			replace esc3er=p0706_g+12 if p0706_n==9
			replace esc3er=p0706_g+12 if p0706_n==10
			replace esc3er=p0706_g+12 if p0706_n==11
			
			replace esc3er=p0706_g+16 if p0706_n==12
			replace esc3er=p0706_g+16 if p0706_n==13
			
			recode esc3er (18/max=18)
			
			replace esc3er=. if esc3er==-1
			
			* escolaridad del principal proveedor
			
			gen educ_o=esc3er if p0701>=5 & p0701<=6
			replace educ_o=escp if p0701==1
			replace educ_o=escm if p0701==2
			replace educ_o=escp if (p0701==3 | p0701==4) & escp>escm
			replace educ_o=escm if (p0701==3 | p0701==4) & escp<escm
			
			* sustituimos por padre cuando no hay informacion de ppe o madre
			
			replace educ_o= escp if educ_o==. 
			
			* sustituimos por madre cuando no hay informacion de ppe o padre
			
			replace educ_o= escm if educ_o==.
		
		
		
		
		
		
		
		
		
	* sociodemographic variables

			* age
			
			gen age=p0202
			
			* sexo
			
			rename p0201 sex
			
			* survey domain 
			
			rename zm domain
			
			* marital status
			
			recode p1301 (1 2=1 "Married/Cohabitation")(3=2 "Divorced/Separated")(4=3 "Widow")(5=4 "Single"), gen(marital_st)
		
		
		label var age "Age respondent"
		label var sex "Sex respondent"
		label var marital_st "Marital Status respondent"
		

		
			
			

* region

		gen region=0
		replace region=3 if ent==1
		replace region=1 if ent==2
		replace region=2 if ent==3
		replace region=5 if ent==4
		replace region=1 if ent==5
		replace region=3 if ent==6
		replace region=5 if ent==7
		replace region=1 if ent==8
		replace region=4 if ent==9
		replace region=2 if ent==10
		replace region=4 if ent==11
		replace region=5 if ent==12
		replace region=4 if ent==13
		replace region=3 if ent==14
		replace region=4 if ent==15
		replace region=3 if ent==16
		replace region=4 if ent==17
		replace region=2 if ent==18
		replace region=1 if ent==19
		replace region=5 if ent==20
		replace region=4 if ent==21
		replace region=4 if ent==22
		replace region=5 if ent==23
		replace region=3 if ent==24
		replace region=2 if ent==25
		replace region=1 if ent==26
		replace region=5 if ent==27
		replace region=1 if ent==28
		replace region=4 if ent==29
		replace region=5 if ent==30
		replace region=5 if ent==31
		replace region=2 if ent==32


			label define region 1 "North" 2 "Nw" 3 "C-North" 4 "Center" 5 "South"
			label values region region

		gen rural = tipo_ageb=="R" 


		
		
		
				** Standardize 
			
			summ perind [aw=facinp]
			gen mean=r(mean)
			gen sd=r(sd)
			gen perindstd=(perind-mean)/sd
			drop mean sd

	
					summarize ita_colorstd [aw=facinp]
					gen ita_mm = (ita_colorstd- r(min)) / (r(max) - r(min))
				
					
					summarize assets_dstd [aw=facinp]
					gen assets_mm = (assets_dstd - r(min)) / (r(max) - r(min))
					
							summarize educ_dstd [aw=facinp]
					gen educ_mm = (educ_dstd- r(min)) / (r(max) - r(min))
					
					
					
					
					
			*** C) Dependent variables var 
			
						* Define at least one indigenous 
		gen atleastone_ind = mother_ind==1 | father_ind==1
		gen both_ind = mother_ind==1 & father_ind==1
		gen both_mes = mother_mes==1 & father_mes==1

			* Match between self and parent identification 
		egen intergen_ind = group(indigenar mestizar atleastone_ind) 
	
		table intergen_ind , stat(mean indigenar mestizar atleastone_ind)	

			lab def intergen_ind 2 "left to none " 4 "left to mes" 6 "stayed ind" 8 "stay ind AND mes" 1 "non ind non mes" 7 "entered ind and mes" 5 "entered ind" 3"only mes"
	lab val intergen_ind intergen_ind 
			
				** Specific Destinations: indigenous origins 	
	
		gen intergen_1 = intergen_ind 
		replace intergen_1 = . if atleastone_ind==0
		
		lab def intergen_1 2 "left to none " 4 "left to mes" 6 "stayed ind" 8 "stay ind AND mes"
		lab val intergen_1 intergen_1 
		
		
	
		** Specific Destinations: non-indigenous origins
		
			gen intergen_2 = intergen_ind 
			replace intergen_2 = . if atleastone_ind==1 
			
			recode intergen_2 (3=1)
			tab intergen_2
			
			lab def intergen_2 1 "stayed non-ind" 7 "entered ind and mes" 5 "entered ind"
			lab val intergen_2 intergen_2 
			
		
					
					
									
		
save "data\intergenmob_ind.dta", replace 
	
	
			
	