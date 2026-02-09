xtset id year
*****VIF*****
reg lnentru did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben
vif
*****Descriptive Statistics*****
sum lnentru did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben 
outreg2 using Descriptive Statistics.doc,replace sum(log) keep(lnentru did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnkejiaozhichu lnurben ) title(Decriptive statistics)

*****Baseline regression*****

*****city-year FE-no contrals*****
xtset id year
reghdfe lnentru did , absorb(id year) vce(r)
outreg2 using Baseline regression.doc,replace bdec(3) tdec(2) ctitle()

*****city-year FE-contrals*****
reghdfe lnentru did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben, absorb(id year) vce(r)
outreg2 using Baseline regression.doc,append bdec(3) tdec(2) ctitle()

****Parallel Trend Test*****

drop current- avg_coef
reghdfe lnentru lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben xh1 xh2 xh3 xh4 xh6 xh7 xh8 xh9 xh10 xh5, absorb(id year) vce(r)

forvalue i=1/4{   

         gen b_`i' = _b[xh`i']

} 
 gen avg_coef = (b_1+b_2+b_3+b_4)/4
 su avg_coef
 return list

coefplot, baselevels ///
keep(xh1 xh2 xh3 xh4 xh5 xh6 xh7 xh8 xh9 xh10) ///
vertical ///
coeflabels(xh1=-5 xh2=-4 xh3=-3 xh4=-2 xh5=-1 xh6=0 xh7=1 xh8=2 xh9=3 xh10=4)yline(0,lcolor(edkblue*0.8)) /// 
xline(5, lwidth(vthin) lpattern(dash) lcolor(teal)) ///
ylabel(,labsize(*0.75)) xlabel(,labsize(*0.75)) ///
ytitle("Estimated coefficients", size(small)) ///
xtitle("Period relative to the event", size(small) margin(t+2)) ///
addplot(line @b @at) ///
ciopts( lpattern(dash) recast(rcap) msize(medium)) ///
 level(95) msymbol(circle_hollow)  ///
transform(*=@-r(mean)) scheme(s1mono) //

*****Placebo Test****

reghdfe lnentru did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben, absorb(id year) vce(r)
estimates store did
didplacebo did, treatvar(did) pbounit rep(1000) seed(1)  

*****PSM-DID****
xtset id year

global xlist"lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben"
set seed 0001
gen tmp=runiform()
sort tmp
psmatch2 did $xlist,out(lnentru) logit ate neighbor(1) common caliper(.05) ties
pstest $xlist,both graph

//Kernel Density Plot//
twoway (kdensity _ps if _treat==1,lp(solid) lw(*2.5))      ///
(kdensity _ps if _treat==0,lp(dash) lw(*2.5)),      ///
ytitle("Kernel Density")    ///
ylabel(,angle(0))    ///
xtitle("Propensity Score")    ///
xscale(titlegap(2))    ///
xlabel(0(0.2)0.8,format(%2.1f))    ///
legend(label(1 "Treated") label(2 "Control") row(2)    ///
 position(12) ring(0))    ///
scheme(s1mono)    //
graph save a1,replace
 
twoway (kdensity _ps if _treat==1,lp(solid) lw(*2.5))      ///
(kdensity _ps if _treat==0&_wei!=.,lp(dash) lw(*2.5)),      ///
ytitle("Kernel Density") ylabel(,angle(0))      ///
xtitle("Propensity Score") xscale(titlegap(2))      ///
xlabel(0(0.2)0.8,format(%2.1f))      ///
legend(label(1 "Treated") label(2 "Control") row(2)      ///
 position(12) ring(0))      ///
scheme(s1mono)
graph save a2,replace
graph combine a1.gph a2.gph,scheme(burd)
gen common=_support
drop if common==0

reghdfe lnentru did ,absorb(id year) vce(r)
outreg2 using "PSM.doc", append ctitle() ///
    keep(lnentru did ) ///
    bdec(3) sdec(3) ///
    addstat("N", e(N)) ///
    addtext("year", "yes", "area", "yes")


reghdfe lnentru did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry  lnurben,absorb(id year) vce(r)

outreg2 using "PSM.doc", append ctitle() ///
    keep(lnentru did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben) ///
    bdec(3) sdec(3) ///
    addstat("N", e(N)) ///
    addtext("year", "yes", "area", "yes")

	
	
**Kernel matching
psmatch2 did $xlist,out(lnentru) logit ate ties common kernel
reghdfe lnentru did ,absorb(id year) vce(r)
drop common
gen common=_support
drop if common==0
reghdfe lnentru did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry  lnurben,absorb(id year) vce(r)

**Caliper matching
psmatch2 did $xlist,out(lnentru) logit ate ties common radius caliper(.01)
drop common
gen common=_support
drop if common==0
reghdfe lnentru did ,absorb(id year) vce(r)
reghdfe lnentru did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry  lnurben,absorb(id year) vce(r)

**Nearest neighbor matching (1:2) 
psmatch2 did $xlist,out(lnentru) logit ate ties common n(2) caliper(.05)
drop common
gen common=_support
drop if common==0
reghdfe lnentru did ,absorb(id year) vce(r)
reghdfe lnentru did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry  lnurben,absorb(id year) vce(r)

*****Goodman-Bacon decomposition of the DID estimation*****
ddtiming lnentru did, i(id) t(year)

*****Excluding direct-administered Municipalities*****
reghdfe lnentru did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben if id!=1 & id!=2 & id!=68 & id!=223, absorb(id year) vce(r)


*****Excluding the Impact of COVID-19*****
reghdfe lnentru did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben if year<2020, absorb(id year) vce(r)


*****Excluding Policy_CBEC*****
reghdfe lnentru did Policy_CBEC lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben, absorb(id year) vce(r)

*****Excluding Policy_Smart*****
reghdfe lnentru did Policy_Smart lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben , absorb(id year) vce(r)


*****Excluding Policy_CBEC and Policy_Smart*****
reghdfe lnentru did Policy_CBEC Policy_Smart lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben , absorb(id year) vce(r)


*****Endogeneity Test*****
reghdfe did ns5 lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben,absorb(id year) vce(r)

ivreghdfe lnentru lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben (did=ns5),absorb(id year) r first 

*****Mechanism Analysis*****
reghdfe lnperpatent did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben, absorb( id year) vce(r)

reghdfe lntalent did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben, absorb( id year) vce(r)

reghdfe lnsame did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben, absorb( id year) vce(r)

reghdfe lncorss did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnurben, absorb( id year) vce(r)


*****Heterogeneity regarding the Level of Intellectual Property Rights (IPR) Protection*****
reghdfe lnentru i.did##c.pro1 lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnchengzhen, absorb( id year) vce(r)


*****Heterogeneity regarding Urban Demographic Aging*****
reghdfe lnentru i.did##c.old65_city_mean lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnchengzhen, absorb( id year) vce(r)

*****Heterogeneity regarding Urban Administrative Hierarchy*****
reghdfe lnentru i.did##i.Hierarchy lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnchengzhen, absorb( id year) vce(r)


*****Heterogeneity across HTM Sub-sectors*****
					
gen lnentur1=ln(1+InfoChem)
gen lnentur2=ln(1+Pharma)
gen lnentur3=ln(1+Elec_Telecom)
gen lnentur4=ln(1+Aerospace)
gen lnentur5=ln(1+Comp_Office)
gen lnentur6=ln(1+GenInstr)

xtset id year
reghdfe lnentur1 did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnchengzhen, absorb(id year) vce(r)

reghdfe lnentur2 did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnchengzhen, absorb(id year) vce(r)

reghdfe lnentur3 did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnchengzhen, absorb(id year) vce(r)

reghdfe lnentur4 did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnchengzhen, absorb(id year) vce(r)

reghdfe lnentur5 did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnchengzhen, absorb(id year) vce(r)

reghdfe lnentur6 did lnfdi lnperroad lnhouseprice lnpergdp lnpopulationdensity lnindustry lnchengzhen, absorb(id year) vce(r)
 





