* This code creates a codebook for the intermediate dataset. 

* The folder structure has to be as follows: 


*cannabis_lta/
*#|-	code      # Where the scripts are stored
*|-	data      # Data files organized as follows
*|	|-	1_raw			# All files as obtained from the source
*	|-	2_intermediate 	# All intermediate dataset
*	|-	3_analytic		# Analytic datasets created


import excel "Z:\cerdam01labSpace\MAIN DATA FILES\Policy Data\MML RML Policy\Source data\CMS project\MML_RML_policies_03122020_DCupdate.xlsx", sheet("Sensitivity") firstrow clear

rename STUSAB stateabbr
rename STNAME statename

gen date_MML_HOME_CULT_LAW = monthly(MML_HOME_CULT_LAW, "MY")
gen date_RML_HOME_CULT_LAW = monthly(RML_HOME_CULT_LAW, "MY")
gen date_MML_OUTLET = monthly(MML_OUTLET, "MY")


format date_MML_HOME_CULT_LAW %tm 
format date_RML_HOME_CULT_LAW %tm 
format date_MML_OUTLET %tm 


gen year_MML_HOME_CULT_LAW=year(dofm(date_MML_OUTLET))
gen month_MML_HOME_CULT_LAW=month(dofm(date_MML_OUTLET))

gen year_MML_OUTLET=year(dofm(date_MML_OUTLET))
gen month_MML_OUTLET_LAW=month(dofm(date_MML_OUTLET))

gen year_RML_HOME_CULT_LAW=year(dofm(date_RML_HOME_CULT_LAW))
gen month_RML_HOME_CULT_LAW=month(dofm(date_RML_HOME_CULT_LAW))



save "..\data\2_intermediate\homecultivation.dta", replace


******
* Read dataset created with 00a_clean_rml_policydata.ipynb
use "..\data\2_intermediate\APIS\firstyear\cannabispol_2013_2024.dta", clear


rename statename stname
rename stateabbr stabbr
rename statefips stfips

tab rml year
tab year regagency
tab  regagency productspermitted
tab  regagency year
*egen retailsales_onpremises2 =group( retailsales_onpremises )
tab  retailsales_onpremises year
*tab  retailsales_onpremises2 year
tab  retailsales_offpremises year
*egen retailsales_offpremises2 =group( retailsales_offpremises )
*tab  retailsales_offpremises2 year
tab  pricingcontrols year
*tab  pricingcontrols
tab  vertprohibited year
tab  industrymakeup year
*tab  trackingreq year
tab  pesticides year
egen pesticides2=group(pesticides)
*tab  pesticides2 year
*tab  advertising_youth year
*egen advertising_youth2 =group( advertising_youth )
tab  advertising_gen year
*egen advertising_gen2 =group( advertising_gen )

tab  publicuse year
*egen publicuse2 =group( publicuse )

tab  homedelivery year
*egen homedelivery2 =group( homedelivery )

tab  opencontainer year
*egen opencontainer2 =group( opencontainer )

*egen taxes_cat = group(taxes)

*egen impaireddrivingproh_cat = group(impaireddrivingproh)
*egen underageproh_cat = group(underageproh)

***
* Create analytic dataset

* Medical marijuana laws
* Dates obtained from: https://www.mpp.org/issues/medical-marijuana/state-by-state-medical-marijuana-laws/medical-marijuana-program-implementation-timeline/

gen mml=0
replace mml=1 if stabbr=="CA" & year>=1996
replace mml=1 if stabbr=="OR" & year>=1998
replace mml=1 if stabbr=="AK" & year>=1998
replace mml=1 if stabbr=="WA" & year>=1998
replace mml=1 if stabbr=="ME" & year>=1999
replace mml=1 if stabbr=="HI" & year>=2000
replace mml=1 if stabbr=="NV" & year>=2000
replace mml=1 if stabbr=="CO" & year>=2000
replace mml=1 if stabbr=="MD" & year>=2000
replace mml=1 if stabbr=="MT" & year>=2004
replace mml=1 if stabbr=="VT" & year>=2004
replace mml=1 if stabbr=="RI" & year>=2006
replace mml=1 if stabbr=="NM" & year>=2007
replace mml=1 if stabbr=="MI" & year>=2008
replace mml=1 if stabbr=="AZ" & year>=2010
replace mml=1 if stabbr=="NJ" & year>=2010
replace mml=1 if stabbr=="DE" & year>=2011
replace mml=1 if stabbr=="DC" & year>=2011
replace mml=1 if stabbr=="CT" & year>=2012
replace mml=1 if stabbr=="MA" & year>=2012
replace mml=1 if stabbr=="IL" &  year>2013 /*August 1s 2013 */
replace mml=1 if stabbr=="NH" &  year>2013 /*July 23rd 2013 */
replace mml=1 if stabbr=="MD" &  year>2014 /*April 14 rd 2014 */
replace mml=1 if stabbr=="MN" &  year>2014 /*May 29, 2014 */
replace mml=1 if stabbr=="NY" &  year>2014 /*July 5th, 2014 */
*replace mml=1 if stabbr=="GA" &  year>=2015, GA is only a low THC cannabis state 
replace mml=1 if stabbr=="LA" &  year>2016 /*May 19, 2016 */
replace mml=1 if stabbr=="FL" & year>2016 /*Nov. 2016*/
replace mml=1 if stabbr=="ND" & year>2016 /*Nov. 2016*/
replace mml=1 if stabbr=="OH" &  year> 2016 /*June 2016*/
replace mml=1 if stabbr=="PA" &  year> 2016 /*April 17 2016*/
replace mml=1 if stabbr=="WV" &  year>2017  /*April 2017*/
replace mml=1 if stabbr=="OK" & year>2018 /*June 26, 2018 */
replace mml=1 if stabbr=="MO" & year>2018 /* Nov 2018 */
replace mml=1 if stabbr=="UT" & year>2018 /* Nov 2018 */
replace mml=1 if stabbr=="SD" & year>2020 /* Nov. 2020 */
replace mml=1 if stabbr=="VA" &  year>2020 /* June 2020 */
replace mml=1 if stabbr=="AL" &  year>2021 /* May 2021 */
replace mml=1 if stabbr=="MS" &  year> 2018 /* Nov 2018 */
replace mml=1 if stabbr=="KY" &  year>=2023


* Generate a variable that is years since MML using the dates from above
gen mml_year = 0
replace mml_year=1996 if stabbr=="CA" 
replace mml_year=1998 if stabbr=="OR"
replace mml_year=1998 if stabbr=="AK"
replace mml_year=1998 if stabbr=="WA"
replace mml_year=1999 if stabbr=="ME"
replace mml_year=2000 if stabbr=="HI" 
replace mml_year=2000 if stabbr=="NV" 
replace mml_year=2000 if stabbr=="CO" 
replace mml_year=2000 if stabbr=="MD" 
replace mml_year=2004 if stabbr=="MT" 
replace mml_year=2004 if stabbr=="VT" 
replace mml_year=2006 if stabbr=="RI" 
replace mml_year=2007 if stabbr=="NM" 
replace mml_year=2008 if stabbr=="MI" 
replace mml_year=2010 if stabbr=="AZ" 
replace mml_year=2010 if stabbr=="NJ" 
replace mml_year=2011 if stabbr=="DE" 
replace mml_year=2011 if stabbr=="DC"
replace mml_year=2012 if stabbr=="CT"
replace mml_year=2012 if stabbr=="MA"
replace mml_year=2013 if stabbr=="IL"
replace mml_year=2013 if stabbr=="NH"
replace mml_year=2014 if stabbr=="MD"
replace mml_year=2014 if stabbr=="MN"
replace mml_year=2014 if stabbr=="NY"
*replace mml_year=1 if stabbr=="GA" &  year>=2015, GA is only a low THC cannabis state 
replace mml_year=2016 if stabbr=="LA"
replace mml_year=2016 if stabbr=="FL"
replace mml_year=2016 if stabbr=="ND"
replace mml_year=2016 if stabbr=="OH"
replace mml_year=2016 if stabbr=="PA"
replace mml_year=2017 if stabbr=="WV"
replace mml_year=2018 if stabbr=="OK"
replace mml_year=2018 if stabbr=="MO"
replace mml_year=2018 if stabbr=="UT"
replace mml_year=2020 if stabbr=="SD"
replace mml_year=2020 if stabbr=="VA"
replace mml_year=2021 if stabbr=="AL"
replace mml_year=2018 if stabbr=="MS"
replace mml_year=2023 if stabbr=="KY"

gen years_since_mml = 0
replace years_since_mml=  year - mml_year if mml==1


* Retail sales 
* Dates from the notes in the APIS databse
gen rmlsl = 0 
replace rmlsl = 1 if stabbr=="AK" & year > 2016 /* sales began Oct 29 2016 */
replace rmlsl = 1 if stabbr=="AZ" & year > 2021 /* sales began January 22, 2021 */
replace rmlsl = 1 if stabbr=="CA" & year >= 2018 /* sales began Jan 1st 2018 */
replace rmlsl = 1 if stabbr=="CO" & year >= 2014 /* sales began Jan 1st 2014 */
replace rmlsl = 1 if stabbr=="CT" & year > 2023 /* sales began Jan 10 2023 */
replace rmlsl = 1 if stabbr=="IL" & year >= 2020 /* sales began Jan 1st 2020 */
replace rmlsl = 1 if stabbr=="ME" & year > 2020 /* sales began Oct 9 2020 */
replace rmlsl = 1 if stabbr=="MD" & year > 2023 /*Retail sales of adult-use cannabis are not authorized before July 1, 2023.Â */
replace rmlsl = 1 if stabbr=="MA" & year > 2018 /* sales began Nov 20 2018 */
replace rmlsl = 1 if stabbr=="MI" & year > 2019 /* sales began Dec 1 2019 */
replace rmlsl = 1 if stabbr=="MO" & year > 2023 /* sales began Feb 3 2023 */
replace rmlsl = 1 if stabbr=="MT" & year >= 2022 /* sales began Jan 1 2022 */ 
replace rmlsl = 1 if stabbr=="NJ" & year > 2022 /*sales began April 21, 2022 */
replace rmlsl = 1 if stabbr=="NV" & year > 2017 /* sales began Jul 1 2017 */
replace rmlsl = 1 if stabbr=="NM" & year > 2022 /* sales began Apr 1 2022 */
replace rmlsl = 1 if stabbr=="NY" & year > 2022 /* sales began Dec 29 2022 */
replace rmlsl = 1 if stabbr=="OR" & year >= 2017 /* sales began Oct 2016 */
replace rmlsl = 1 if stabbr=="RI" & year > 2022 /* sales began December 1, 2022 */
replace rmlsl = 1 if stabbr=="VT" & year > 2022 /* sales began Oct 1 2022 */
replace rmlsl = 1 if stabbr=="WA" & year > 2014 /*sales began July 8, 2014. */

** Not yet a market VA not yet taken steps for a retail mkt, OH as of Jan 2024 had not begun, MN expected to begin in 2025, DE maybe March 2025


* Is there a public health or consumer protection agency among the regulatory agencies?
gen regag=0 /*does not apply*/
replace regag=1 if regagency!="" /*no public health agency*/
replace regag=2 if strpos(regagency, "Health") | strpos(regagency, "Consumer Protection")
replace regag=1 if regag!=2 & rml==1

*
gen lcauth=0
replace lcauth=1 if localauthority == "Local Control"  /* "Local Authority" */
replace lcauth=2 if localauthority == "Both"  /* "Both" */


* Products permitted are edibles allowed?
gen edib=0 /*does not apply*/
replace edib=1 if productspermitted!=""  /*no edibles allowed*/
replace edib=2 if strpos(productspermitted, "Edibles")   /*edibles allowed*/

gen conc=0 /*does not apply*/
replace conc=1 if productspermitted!=""  /*no concentrates allowed*/
replace conc=2 if strpos(productspermitted, "Concentrates")   /*concentrates allowed*/

*First bill regulating production and sale fo delta 8 emerged in June 2022 with Lousiana

gen hemp=0 

*Delta-8 and hemp derived products became legal through the farm bill on December 2018
*Sources: https://www.mpp.org/assets/pdf/policy/federal/delta8/MPPsStatebyStateGuidetoHempIntoxicantsRegulations-Main.pdf?v=1716356049

* Prior to December 2018 unless legal in a state, it would be classified as does not apply 

* 0 - Does not apply
* 1 - Legal/Unregulated though state 
* 2 - Regulated
* 3 - Banned or Restricted



replace hemp=1 if year>=2019 /*Farm Bill 2018 */ 

replace hemp=1 if stname =="Alabama" & year>2019 /* May 2019 */
replace hemp=3 if stname =="Alaska" & year>=2019 /* Has never been legal it is actually banned */ 
replace hemp=1 if stname =="Arizona"  & year>=2019 /* With the farm bill on December 2018 */
replace hemp=1 if stname =="Arkansas"  & year>=2019 
replace hemp=3 if stname =="California"  & year> 2021  /* 10/06/2021 https://leginfo.legislature.ca.gov/faces/billStatusClient.xhtml?bill_id=202120220AB45 */
replace hemp=3 if stname =="Colorado" & year > 2023 /* June 7 2023 https://leg.colorado.gov/bills/sb23-271 */
replace hemp=2 if stname =="Connecticut"  & year > 2023 /* July 1 2023 https://www.cga.ct.gov/2023/act/pa/pdf/2023PA-00079-R00HB-06699-PA.pdf */
replace hemp=3 if stname =="Delaware"  & year > 2018 /*Prohibited under state law */
replace hemp=1 if stname =="Florida" & year> 2019 /* 6/25/2019 to align wiht Farm Bill https://www.flsenate.gov/Session/Bill/2019/01020 */
replace hemp=1 if stname =="Georgia" & year> 2019  /* 2/10/2019 align with Farm Bill https://www.billtrack50.com/billdetail/1062771 */
replace hemp=2 if stname =="Hawaii" & year> 2020 /* Legalized https://health.hawaii.gov/medicalcannabis/files/2022/05/Chapter-11-850-Hawaii-Administrative-Interim-Rules-Effective-April-29-2022.pdf */
replace hemp=3 if stname =="Hawaii" & year> 2022 /* Added prohibitions fpr edible and inhalable hemp products https://health.hawaii.gov/medicalcannabis/files/2022/05/Chapter-11-850-Hawaii-Administrative-Interim-Rules-Effective-April-29-2022.pdf */
replace hemp=3 if stname =="Idaho" & year> 2021 /* https://legislature.idaho.gov/wp-content/uploads/sessioninfo/2021/legislation/H0126.pdf */
replace hemp=1 if stname =="Illinois" & year>2018 /* https://www.google.com/search?client=firefox-b-1-d&q=illinois+Industrial+Hemp+Act */
replace hemp=1 if stname =="Indiana" & year>=2019 /* https://legiscan.com/IN/text/SB0516/id/2002034 */
replace hemp=1 if stname =="Iowa" & year>=2020 /* https://www.iowaattorneygeneral.gov/media/cms/Hemp_Statement_final_EF65D75D867DF.pdf */
replace hemp=1 if stname =="Kansas"  & year>= 2022 /* https://www.dgcoks.gov/sites/default/files/2023-08/delta8thc.pdf */
replace hemp=1 if stname =="Kentucky"  & year>2019 /* New regulations introduced in August 2023 */
replace hemp=2 if stname =="Louisiana"  & year>2019 /*https://www.leakeandersson.com/louisiana-joins-a-growing-number-of-states-that-have-legalized-industrial-hemp-and-cbd-products/ */
replace hemp=1 if stname =="Maine"  & year>2019 /*https://www.mainelegislature.org/legis/bills/display_ps.asp?paper=SP0585&PID=undefined&snum=129 */
replace hemp=2 if stname =="Maryland"  & year> 2021 /* House Bill 1123 and Senate Bill 788 */
replace hemp=3 if stname =="Massachusetts" & year> 2023 /* https://www.mass.gov/doc/delta-8-thc/download */ 

replace hemp=2 if stname =="Michigan" & year> 2021 /* https://www.fraserlawfirm.com/blog/2021/07/governor-whitmer-signs-law-regulating-delta-8-thc-manufacturing-and-sales-starting-october-11-2021/ */

replace hemp=1 if stname =="Minnesota" & year> 2015
replace hemp=2 if stname =="Minnesota" & year> 2022 /* https://legiscan.com/MN/text/HF100/id/2814484 & https://content.next.westlaw.com/practical-law/document/I6e8a95cf021411ed9f24ec7b211d8087/Minnesota-Legalizes-Edible-Cannabinoid-Products-Containing-Hemp-Derived-THC?viewType=FullText&transitionType=Default&contextData=(sc.Default) 
*/

replace hemp=3 if stname =="Mississippi" & year>2019 /* https://www.mdac.ms.gov/hemp-cultivation-in-ms/ */

replace hemp=1 if stname =="Missouri" & year>2018 /* https://mogreenway.com/2019/06/25/hemp-groups-applaud-gov-parson-signing-of-hemp-bill/ */
replace hemp=3 if stname =="Montana" & year>2019

replace hemp=1 if stname =="Nebraska" & year>=2019 /*https://nebraskalegislature.gov/FloorDocs/106/PDF/Slip/LB657.pdf */

replace hemp=3 if stname =="Nevada" & year>2021 /*https://ccb.nv.gov/wp-content/uploads/2022/01/SB49_EN.pdf*/

replace hemp=2 if stname =="New Hampshire" & year>=2024 /* https://legiscan.com/NH/text/HB611/id/2813657 only passed in Aug 2023 */

replace hemp=1 if stname =="New Jersey" & year>=2024 /* First regulation mirrored the farm bill, new changes introduced in 2024 https://natlawreview.com/article/oh-my-hemp-legality-intoxicating-hemp-products-and-problems-new-jerseys-new-hemp */

replace hemp=1 if stname =="New Mexico" & year> 2019 /* Feb 2019 https://www.nmlegis.gov/Legislation/Legislation?Chamber=H&LegType=B&LegNo=581&year=19 */

replace hemp=3 if stname =="New York" & year>2021 /* https://area52.com/delta-8-thc-new-york/ */

replace hemp=1 if stname =="North Carolina" & year>=2022 /*Senate Bill 455 */
replace hemp=3 if stname =="North Dakota" & year> 2021 /*https://www.ndda.nd.gov/news/goehring-clarifies-cannabidiol-bill*/
replace hemp=1 if stname =="Ohio" & year> 2019 /* https://search-prod.lis.state.oh.us/api/v2/general_assembly_133/legislation/sb57/05_EN/pdf/ */
replace hemp=1 if stname =="Oklahoma" & year>= 2019 & year>=2021 /* https://oklahomastatecannabis.org/thc/delta-8 */
replace hemp=3 if stname =="Oregon" & year>2022 /* seems like it became legal in 2023 */
replace hemp=1 if stname =="Pennsylvania" & year> 2016 /* HB 967 "https://www.mpp.org/assets/pdf/policy/federal/delta8/MPPsStatebyStateGuidetoHempIntoxicantsRegulations-Main.pdf?v=1716356049"  */

replace hemp=3 if stname =="Rhode Island" & year>2019 /* https://cbdoracle.com/news/policy/rhode-island-delta-8-thc-laws/ */ 

replace hemp=1 if stname =="South Carolina" & year>=2019 /* H3449 */
replace hemp=2 if stname =="South Dakota" & year> 2022 /* House Bill 1008 */
replace hemp=1 if stname =="Tennessee" & year>2023 /* Senate Bill 378 */
replace hemp=1 if stname =="Texas" & year>2019 /* HB 1325 */
replace hemp=3 if stname =="Utah" & year>=2019 /*https://www.theutahbee.com/the-utah-bee/the-legal-loophole-of-delta-8-in-utah*/
replace hemp=3 if stname =="Vermont" & year>2020
replace hemp=2 if stname =="Virginia" & year>2022
replace hemp=3 if stname =="Washington" & year>2021 /* https://cbdoracle.com/wp-content/uploads/2023/10/Conformed-THC-Isomers-Policy-Statement-Washington-Liquor-and-Cannabis-Board.pdf*/
replace hemp=3 if stname =="District of Columbia" & year>2019
replace hemp=3 if stname =="West Virginia" & year>=2023 /*https://www.wvlegislature.gov/bill_status/bills_text.cfm?billdoc=sb220%20sub1%20eng.htm&yr=2023&sesstype=RS&i=220 */
replace hemp=1 if stname =="Wisconsin" & year>2019
replace hemp=1 if stname =="Wyoming" & year>2019



*Retail consumption off premises and on premises
gen rtl = . 
replace rtl = 0 if rml== 0 /* Does not apply */
replace rtl = 0 if rml== 1 & retailsales_offpremises=="No" & retailsales_onpremises=="No"
replace rtl = 1 if rml== 1 & retailsales_offpremises=="Yes – License Required" & retailsales_onpremises=="No"
replace rtl = 2 if rml== 1 & retailsales_offpremises=="Yes – License Required" & retailsales_onpremises=="Yes – License Required"


* Public use
gen pblus = 0 /*does not apply*/
replace pblus = 1 if publicuse == "Restricted" /*Restricted*/
replace pblus = 2 if publicuse == "Prohibited" /*Prohibited*/

gen pblus2 = 0 /*does not apply*/
replace pblus2 = 1 if pblus == 2 /*Prohibited*/


* Home cultivation

gen  stateabbr = stabbr
gen  statename = stname
merge m:1 stateabbr statename using "..\data\2_intermediate\homecultivation.dta"

gen mmlhc = 0 
replace mmlhc = 1 if year> year_MML_HOME_CULT_LAW 
replace mmlhc = 1 if year== year_MML_HOME_CULT_LAW  & month_MML_HOME_CULT_LAW==1

gen rmlhc = 0 
replace rmlhc = 1 if year> year_RML_HOME_CULT_LAW
replace rmlhc = 0 if year== year_RML_HOME_CULT_LAW & month_RML_HOME_CULT_LAW==1

tab year rmlhc
tab year mmlhc

* NY changed home cultivation for medical programs and now since 2022 they allow
* https://www.networkforphl.org/wp-content/uploads/2022/11/Regulation-of-Home-Cultivation-in-Adult-Use-States.pdf
replace mmlhc=1 if stabbr == "NY" & year>=2022

* Connecticut began allowing patients to home cultivate cannabis
*https://portal.ct.gov/governor/news/press-releases/2021/06-2021/governor-lamont-signs-bill-legalizing-and-safely-regulating-adult-use-cannabis?language=en_US
*Patients who are participating in Connecticut's medical marijuana program will be permitted to cultivate up to six cannabis plants (three mature, three immature) indoors within their homes beginning October 1, 2021.

replace mmlhc=1 if stabbr == "CT" & year>=2022

* It seems like Minnesota does not explicitly has home cultivation for mml https://www.house.mn.gov/sessiondaily/Story/18227

* For home cultivation in Ohio it has to be through the non-medical program https://www.gafirm.com/legal-blog/ohio-drug-cultivation-laws/#What_Are_Ohios_Marijuana_Growing_Laws

* Delaware does not allow cultivation through the medical program https://www.mpp.org/states/delaware/delaware-sb-17-summary/

* UP TO FOR PLANTS https://cca.virginia.gov/laws/history
replace mmlhc=1 if stabbr == "VA" & year>=2022

*https://cecilcountyhealth.org/resources/public-health-laws-regulations/legalized-recreational-cannabis/leagal-canabis-faq/
* A person 21 years or older may lawfully cultivate up to two plants in their home, out of public view. Likewise, a household may cultivate a maximum of two plants, regardless of how many persons over age 21 live there. Individuals under 21 are not permitted to cultivate cannabis plants. In addition, medical patients registered with the Maryland Cannabis Administration can cultivate two additional plants, for a total of four plants; not to exceed more than four plants in a given residence. Landlords and property owners can prohibit growing cannabis on their properties.

replace mmlhc=1 if stabbr == "MD" & year>=2024

*https://norml.org/news/2022/03/24/south-dakota-governor-signs-legislation-preserving-limited-home-grow-rights-for-patients/
replace mmlhc=1 if stabbr == "SD" & year>=2023


*********** Update MML OUTLET 
gen mmlout = 0
replace mmlout = 1 if year> year_MML_OUTLET 
replace mmlout = 1 if year== year_MML_OUTLET  & month_MML_OUTLET_LAW==1

* Implementation timeline https://www.mpp.org/issues/medical-marijuana/state-by-state-medical-marijuana-laws/medical-marijuana-program-implementation-timeline/

* Alabama 
* Alaska 
* Kentucky

* Michigan https://www.mpp.org/issues/medical-marijuana/state-by-state-medical-marijuana-laws/medical-marijuana-program-implementation-timeline/
replace mmlout =1 if year>2021 & stabbr=="MI" 

* Missouri, sales began Oct 2020
*https://www.cannabisbusinesstimes.com/interviews-opinion/news/15689875/a-look-at-the-two-missouri-dispensaries-that-launched-the-states-first-medical-cannabis-sales
replace mmlout =1 if year>2020 & stabbr=="MO" 


* South Dakota https://www.dakotanewsnow.com/2021/06/25/south-dakotas-first-medical-marijuana-dispensary-opening-flandreau/?utm_source=chatgpt.com
*  first dispensary opened on July 1, 2021,
replace mmlout =1 if year>2021 & stabbr=="SD" 

* Utah
* March 2020 https://www.mpp.org/states/utah/
replace mmlout =1 if year>2020 & stabbr=="UT" 

* West Virginia 
* First dispensary opened on November 12, 2021 https://www.mpp.org/states/west-virginia/
replace mmlout =1 if year>2021 & stabbr=="WV" 





*********** Update RMLHC 
* https://casetext.com/statute/arizona-revised-statutes/title-36-public-health-and-safety/chapter-282-responsible-adult-use-of-marijuana/section-36-2852-allowable-possession-and-personal-use-of-marijuana-marijuana-products-and-marijuana-paraphernalia
replace rmlhc=1 if stabbr == "AZ" & year>=2021

*https://legislature.maine.gov/9419
replace rmlhc=1 if stabbr == "ME" & year>=2018

*https://archive.legmt.gov/bills/MCA/title_0160/chapter_0120/part_0010/section_0060/0160-0120-0010-0060.html
replace rmlhc=1 if stabbr == "MT" & year>=2021

*https://econ.unm.edu/common/documents/2023nm-research_stith-etal.pdf
replace rmlhc=1 if stabbr == "NM" & year>=2021

* NY only began in 2024 https://norml.org/news/2024/02/22/new-york-regulators-approve-rules-permitting-home-cultivation-of-cannabis/

* RI https://www.mpp.org/states/rhode-island/summary-of-the-rhode-island-cannabis-act-(s-2430/h-7593)/
replace rmlhc=1 if stabbr == "RI" & year>=2022

*https://www.louisacounty.gov/2458/Virginia-Marijuana-Legalization
replace rmlhc=1 if stabbr == "VA" & year>=2021

*Once legalization went into effect on July 1, 2023, adults 21 and older could legally possess up to 1.5 ounces, 12 grams of concentrated cannabis, and grow up to two plants per household.
*https://www.oberk.com/marijuanalawsbystate
replace rmlhc=1 if stabbr == "MD" & year>=2024

*https://www.oberk.com/marijuanalawsbystate
replace rmlhc=1 if stabbr == "MO" & year>=2023

*https://www.oberk.com/marijuanalawsbystate
replace rmlhc=1 if stabbr == "OH" & year>=2024

* All adults age 21 and over will be permitted to grow a similar number of plants indoors within their homes beginning July 1, 2023. The law includes requirements to keep the plants secure from anyone else. Home grow of up to six cannabis plants is defelonized beginning July 1, 2021, and instead will result in infractions. https://portal.ct.gov/governor/news/press-releases/2021/06-2021/governor-lamont-signs-bill-legalizing-and-safely-regulating-adult-use-cannabis?language=en_US
replace rmlhc=1 if stabbr == "CT" & year>=2024


* Home delivery
gen hmdl = 0 /* does not apply or no law*/
*replace hmdl=1 if homedelivery== "No Law"
replace hmdl=1 if homedelivery== "Allowed" | homedelivery== "Allowed with Restrictions"
replace hmdl=2 if homedelivery== "Prohibited"


gen hmdl2 = 0
replace hmdl2 = 1 if hmdl==2 /* "Explictitly Prohibited" */


** Packaging requirements require serving size
gen pkr=0 /*does not apply*/
replace pkr=2 if strpos(packagingreq, "Serving Size")
replace pkr =1 if packagingreq!="" & pkr!=2



* Warning requiriments include  
gen warnr=0 /*does not apply*/
replace warnr=2 if strpos(warningreq, "Amount of THC") & strpos(warningreq, "Serving Size")
replace warnr =1 if warningreq!="" & warnr!=2

gen warnthc=0 /*does not apply*/
replace warnthc=1 if strpos(warningreq, "Amount of THC")==0 & warningreq!=""
replace warnthc=2 if strpos(warningreq, "Amount of THC")

gen warnsize=0 /*does not apply*/
replace warnsize=1 if strpos(warningreq, "Serving Size")==0 & warningreq!=""
replace warnsize=2 if strpos(warningreq, "Serving Size")



* Advertising general population restricted?
gen adgn=0 /*does not apply*/
replace adgn=1 if advertising_gen == "Placement" | advertising_gen == "Content" /*content*/
replace adgn=2 if advertising_gen == "Both" /*both*/



* Advertising youth restricted?

gen adyth=0 
replace adyth=1 if advertising_youth == "Placement" | advertising_youth == "Content" /*Content*/
replace adyth=2 if advertising_youth == "Both" /*Both*/



* Underage
gen undrg=0 /* does not apply */
replace undrg=1 if underageproh == "Furnishing" /* Furnishing only */
replace undrg=2 if underageproh == "Possession; Furnishing" /* Furnishing + Posession */
replace undrg=3 if underageproh == "Purchase; Possession; Furnishing" /* Furnishing + Purchasing + Posession */
replace undrg=4 if underageproh == "Possession; Consumption; Furnishing" /* Furnishing + Consumption + Posession */
replace undrg=5 if underageproh == "Purchase; Possession; Consumption; Furnishing" /* Furnishing + Purhcasing + Consumption + Posession */


* Underage consumption, posession & furnishing explicitly prohibited
gen undrg2=0
replace undrg2=1 if undrg!=0
replace undrg2=2 if undrg==4 | undrg==5


* Impaired driving
gen drvpr=0 /* does not apply */
*replace drvpr=1 if impaireddrivingproh=="" & rml==1
replace drvpr=1 if strpos(impaireddrivingproh, "Adult: No specific prohibition") & strpos(impaireddrivingproh, "Youth: No specific prohibition")  
replace drvpr=2 if strpos(impaireddrivingproh, "THC limit and evidentiary standard not specified") /* Evidentiary standard NOT specified */
replace drvpr=3 if strpos(impaireddrivingproh, "(not per se)") & strpos(impaireddrivingproh, "Youth: No specific prohibition") /* Evidentiary standard spcified */
replace drvpr=4 if strpos(impaireddrivingproh, "limit (per se)") & strpos(impaireddrivingproh, "Youth: No specific prohibition") /* Evidentiary standard spcified */
replace drvpr=5 if strpos(impaireddrivingproh, "Youth: Prohibited") /* Evidentiary standard spcified */

tab impaireddrivingproh drvpr, mi

gen drvpr2=drvpr 
replace drvpr2=3 if drvpr==4 | drvpr==5


gen drvpr3=drvpr2
replace drvpr3=drvpr2-1 if drvpr3!=0

* Open container
gen opncn=0
replace opncn=1 if rml==1 & opencontainer== ""
replace opncn=1 if opencontainer=="No Law"
replace opncn=2 if opencontainer=="Prohibited"

gen opncn2=0
replace opncn2=1 if opencontainer=="Prohibited"


*** Taxes
* Taxes, THC oriented
gen tax=0 /*does not apply or not specified*/ 
*replace taxes_lca=1 if rml==1 & taxes_cat==. /*not specified*/ 
replace tax=1 if strpos(taxes, "THC")==0 & taxes!=""
replace tax=2 if strpos(taxes, "THC")


gen tax2=0 
/*sales-based only":  (percentage of sales or gross receipts) */
replace tax2=1 if taxes == "15% of sales (producer-level); 10% of sales (retail-level)"
replace tax2=1 if taxes == "25% of sales (producer-level); 25% of sales (processor-level); 25% of sales (retail-level)"
replace tax2=1 if taxes == "37% of sales (retail-level)"
replace tax2=1 if taxes == "17% of sales (retail-level)"
replace tax2=1 if taxes == "15% of sales (producer-level); 15% of sales (retail-level)"
replace tax2 =1 if taxes == "10% of sales (retail-level)"
replace tax2=1 if taxes == "3.75% of sales (retail-level)"
replace tax2=1 if taxes == "10.75% of sales (retail-level)"
replace tax2=1 if taxes == "16% cannabis excise tax (retail-level)"
replace tax2 =1 if taxes == "Optional social equity excise fee of 1/3 of 1% of the statewide average retail price of one ounce of usable personal use cannabis (producer-level)"
replace tax2 =1 if taxes == "12% of sales (retail-level)"
replace tax2 =1 if taxes == "14% of sales (retail-level)"
replace tax2 =1 if taxes == "20% of sales (retail-level)"
replace tax2 =1 if taxes == "10% cannabis excise tax (retail-level)"
replace tax2 =1 if taxes == "6% of sales (retail-level)"

replace tax2 =1 if taxes == "10% of gross receipts (retail level)"
replace tax2 =1 if taxes == "15% of sales (producer-level)"
replace tax2 =1 if taxes == "15% of sales (retail level)"
replace tax2 =1 if taxes == "9% (retail level)"
replace tax2 = 1 if taxes == "15% of sales (retail-level)"


/*weight-based only: (flat rate per ounce, pound, or unit)*/
replace tax2=2  if taxes == "$50 per oz. (producer-level)"
replace tax2=2 if taxes == "$50 per oz. any part of bud/flower, $15 per oz. remainder of plant (producer-level)"
replace tax2=2 if taxes == "$50 per oz. mature bud, $25 per oz. immature bud, $25 per oz. abnormal bud, $15 per oz. remainder of plant, and clones $1 per plant (producer-level)"



/*sales/weight: combination of weight, sales %, */
replace tax2=3 if taxes == "$9.25 per oz. flowers; $2.75 per oz. leaves (producer-level); 15% of sales (retail-level)"
replace tax2=3 if taxes == "$9.25 per oz. flowers; $2.75 per oz. leaves; $1.29 per oz. fresh cannabis plant (producer-level); 15% of sales (retail-level)"
replace tax2=3 if taxes == "Cultivation facility licensees shall pay excise tax of $335 per pound of marijuana flower or mature marijuana plants, $94 per pound of marijuana trim, $1.50 per immature marijuana plant or seedling, and $0.30 per marijuana seed sold to other licensees in the State; 10% of sales (retail-level)."
replace tax2=3 if taxes == "$9.65 per oz. flowers; $2.87 per oz. leaves; $1.35 per oz. fresh cannabis plant (producer-level); 15% of sales (retail-level)"
replace tax2=3 if taxes == "Cultivation facility licensees shall pay excise tax of $335 per pound of marijuana flower or mature marijuana plants, $94 per pound of marijuana trim, $1.50 per immature marijuana plant or seedling, and $0.30 per marijuana seed sold to other licensees in the State; 10% of sales (retail-level).Beginning July 1, 2021, a cultivation facility licensee shall pay an excise tax of $35 per mature marijuana plant sold to other licensees in the State."
replace tax2=3 if taxes == "$10.08 per oz. flowers; $3.00 per oz. leaves; $1.41 per oz. fresh cannabis plant (producer-level); 15% of sales (retail-level)"
/*potency based: (based on THC content)*/
replace tax2=4 if tax==2 

******************************


*1 weight only
*2 price only
*3 price and weight
*4 THC based
*5 Other


gen tax3=0



replace tax3 = 2 if taxes == "15% of sales (producer-level); 10% of sales (retail-level)" /* Price only */
replace tax3 = 2 if taxes == "25% of sales (producer-level); 25% of sales (processor-level); 25% of sales (retail-level)" /* Price only */
replace tax3 = 1 if taxes == "$50 per oz. (producer-level)" /* Weight only */
replace tax3 = 2 if taxes == "37% of sales (retail-level)" /*Price only */
replace tax3 = 1 if taxes == "$50 per oz. any part of bud/flower, $15 per oz. remainder of plant (producer-level)" /*	Weight only */
replace tax3 = 2 if taxes == "17% of sales (retail-level)"	/* Price only */
replace tax3 = 3 if taxes == "$9.25 per oz. flowers; $2.75 per oz. leaves (producer-level); 15% of sales (retail-level)" /* Price + Weight */
replace tax3 = 2 if taxes == "15% of sales (producer-level); 15% of sales (retail-level)" /* Price only */
replace tax3 = 2 if taxes == "10% of sales (retail-level)"	/* Price only*/
replace tax3 = 2 if taxes == "3.75% of sales (retail-level)" /* Price only */
replace tax3 = 3 if taxes == "$9.25 per oz. flowers; $2.75 per oz. leaves; $1.29 per oz. fresh cannabis plant (producer-level); 15% of sales (retail-level)" /*	Price + Weight */
replace tax3 = 3 if taxes == "Cultivation facility licensees shall pay excise tax of $335 per pound of marijuana flower or mature marijuana plants, $94 per pound of marijuana trim, $1.50 per immature marijuana plant or seedling, and $0.30 per marijuana seed sold to other licensees in the State; 10% of sales (retail-level)." /*	Price + Weight */

replace tax3 = 2 if taxes == "10.75% of sales (retail-level)"/* Price only */
replace tax3 = 1 if taxes == "$50 per oz. mature bud, $25 per oz. immature bud, $25 per oz. abnormal bud, $15 per oz. remainder of plant, and clones $1 per plant (producer-level)" /* Weight only */
replace tax3 = 4 if taxes == "7% of gross receipts (producer-level); 10% for products with 35% THC level or less, 25% for products with more than a 35% THC level, and 20% for cannabis infused products (retail-level)" /* THC-based */
replace tax3 = 3 if taxes == "$9.65 per oz. flowers; $2.87 per oz. leaves; $1.35 per oz. fresh cannabis plant (producer-level); 15% of sales (retail-level)"/*	Price + Weight */
replace tax3 = 2 if taxes == "16% cannabis excise tax (retail-level)"	/*Price only */
replace tax3 = 4 if taxes == "$0.00625 per mg of total THC for cannabis plant material; $0.0275 per mg of total THC for cannabis edible; $0.009 per mg of total THC for cannabis (retail-level)"	/* THC-based */
replace tax3 = 3 if taxes == "Cultivation facility licensees shall pay excise tax of $335 per pound of marijuana flower or mature marijuana plants, $94 per pound of marijuana trim, $1.50 per immature marijuana plant or seedling, and $0.30 per marijuana seed sold to other licensees in the State; 10% of sales (retail-level).Beginning July 1, 2021, a cultivation facility licensee shall pay an excise tax of $35 per mature marijuana plant sold to other licensees in the State."  /* Price + Weight */

replace tax3 = 5 if taxes == "Optional social equity excise fee of 1/3 of 1% of the statewide average retail price of one ounce of usable personal use cannabis (producer-level)"/*	Other */
replace tax3 = 2 if taxes == "12% of sales (retail-level)"/* Price only */
replace tax3 = 4 if taxes == "$0.005 per mg of total THC for cannabis flower material; $0.008 per mg of total THC for concentrates; $0.03 per mg of total THC for cannabis edible; 9% of sales (retail-level)"	/* THC-based*/
replace tax3 = 2 if taxes == "14% of sales (retail-level)" /* Price only */
replace tax3 = 2 if taxes == "20% of sales (retail-level)" /*Price only */
replace tax3 = 2 if taxes ==  "10% cannabis excise tax (retail-level)" /* Price only */
replace tax3 = 2 if taxes == "6% of sales (retail-level)" /* Price only */

replace tax3 = 2  if taxes == "10% of gross receipts (retail level)"| taxes ==  "15% of sales (producer-level)" | taxes ==  "15% of sales (retail level)" | taxes =="9% (retail level)" | taxes == "15% of sales (retail-level)" 

replace tax3 = 3 if taxes == "$10.08 per oz. flowers; $3.00 per oz. leaves; $1.41 per oz. fresh cannabis plant (producer-level); 15% of sales (retail-level)"

rename pricingcontrols prcng  

* From https://www.networkforphl.org/wp-content/uploads/2022/11/THC-limits-for-Adult-Use-Cannabis-Products.pdf

* Based on notes	
gen thclim=0 
replace thclim=1 if stateabbr=="AK" & year>=2017
replace thclim=1 if stateabbr=="AZ" & year>=2022
replace thclim=1 if stateabbr=="CO" & year>=2015
replace thclim=1 if stateabbr=="CT" & year>=2022
replace thclim=1 if stateabbr=="IL" & year>=2020
replace thclim=1 if stateabbr=="ME" & year>=2019

replace thclim=1 if stateabbr=="MA" & year>=2020	
replace thclim=1 if stateabbr=="MI" & year>=2020
replace thclim=1 if stateabbr=="MI" & year>=2024

replace thclim=1 if stateabbr=="MT" & year>=2022
replace thclim=1 if stateabbr=="NV" & year>=2018
replace thclim=1 if stateabbr=="NJ" & year>=2024
replace thclim=1 if stateabbr=="NM" & year>=2024

replace thclim=1 if stateabbr=="OR" & year>=2016
replace thclim=1 if stateabbr=="VT" & year>=2022
replace thclim=1 if stateabbr=="WA" & year>=2015



gen estlm=0


* https://www.cannabispublicpolicyconsulting.com/wp-content/uploads/2024/01/LicenseCapMemo.pdf

* AZ, MD, NJ, NY, VA, WA


*Arizona 
* The Department is authorized to accept licenses from early applicants between 
* 1/19/2021 and 3/9/2021. Early applicants include previously licensed nonprofit 
* medial marijuana establishments and entities applying to operate in a county 
* where two or fewer nonprofit medical marijuana establishments exist. 
* After issuing licenses to qualified Early Applicants and to the applicants 
* who qualify under the Social Equity Ownership Program, the Department may not 
* issue more than one Marijuana Establishment License for every 10 registered pharmacies.



* The Liquor and Cannabis Board has capped the number of retail marijuana stores at 334 statewide. The number of stores is also capped per county, based on population. 
* https://www.mpp.org/states/washington/washingtons-i-502/

* https://lcb.wa.gov/mj2015/fact-sheet

* State-wide license caps 

replace estlm = 1 if stateabbr=="WA" & rml ==1


*https://www.azleg.gov/ars/36/02854.htm 
replace estlm = 1 if stateabbr=="AZ" & rml ==1


*Maryland 1000 ft from another dispensary, close to primary, secondary or childcare centers
*https://mgaleg.maryland.gov/2024RS/Statute_Web/gab/36-410.pdf*/

replace estlm = 1 if stateabbr=="MD" & rml ==1

replace estlm = 1 if stateabbr=="NJ" & rml ==1
replace estlm = 1 if stateabbr=="NY" & rml ==1

replace estlm = 1 if stateabbr=="VA" & rml ==1


* Local authorities can limit cannabis establishments
* CA, CO, MA, NM, AK, CT
*gen caplcl = 0 

*replace caplcl = 1 if stateabbr == "CA" & rml ==1 
*replace caplcl = 1 if stateabbr == "CO" & year>=2015
*replace caplcl = 1 if stateabbr == "MA" & year>=2015
*replace caplcl = 1 if stateabbr == "NM" & rml ==1 
*replace caplcl = 1 if stateabbr == "AK" & year>=2015
*replace caplcl = 1 if stateabbr == "CT" & rml==1

rename vertprohibited vertprh
rename pesticides2 pest
rename trackingreq track


keep stname stabbr stfips year rml mmlhc mmlout years_since_mml mml_year /// 
	rmlhc hmdl hmdl2 pkr warnr warnthc ///
	warnsize adgn adyth undrg undrg2 drvpr drvpr2 drvpr3 opncn opncn2 ///
	tax tax2 prcng thclim estlm mml rmlsl regag lcauth edib conc hemp ///
	rtl pblus pblus2 vertprh pest track
	
tostring year, replace

gen styr=stabbr+year

egen id=group(styr)

destring year, replace

order id styr stname stabbr stfips year, first 


gen pkwrn=0
replace pkwrn=1 if pkr == 2 | warnr == 2


export delimited using "..\data\3_analytic\cannabis_lca_analytic_2013_2024_updated.csv", replace

export delimited using "D:\My Drive\CannabisLaws_LTA\data\3_analytic\cannabis_lca_analytic_2013_2024_updated.csv", replace
export delimited using "D:\My Drive\can_lca\data\3_analytic\cannabis_lca_analytic_2013_2024_updated.csv", replace

drop id  styr

tostring year, replace


gen id=stabbr+year
keep if year >= "2020"

egen styr=group(id)

export delimited using "..\data\3_analytic\cannabis_lca_analytic_2020_2024_updated.csv", replace


*gen yr= substr(year, 3, 2)
*destring year yr, replace

*reshape wide rml-estlm, i(stname stabbr stfips) j(yr)

*export delimited using "D:\My Drive\can_lca\data\3_analytic\cannabis_lca_analytic_2013_2023_updated_wide.csv", replace

*save "..\data\_intermediate\APIS\cannabispol_2013_2023.dta", clear
