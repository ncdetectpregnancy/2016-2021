/*   START OF NODE: 3. AORs and charts   */
%LET _CLIENTTASKLABEL='3. AORs and charts';
%LET _CLIENTPROCESSFLOWNAME='Process Flow';
%LET _CLIENTPROJECTPATH='Z:\NC DETECT\NC DETECT 2022.egp';
%LET _CLIENTPROJECTPATHHOST='UNC-PF2BDXGN';
%LET _CLIENTPROJECTNAME='NC DETECT 2022.egp';
%LET _SASPROGRAMFILE='';
%LET _SASPROGRAMFILEHOST='';

PROC FREQ data=ncallyears; /*TABLES with missing values included in percentages*/
	TABLES Visit_Year / Missing;
	TABLES Age_Group / Missing;
	TABLES Race_Nounknowns / Missing;
	TABLES Ethnicity_Nounknowns / Missing;
	TABLES County_Type / Missing;
/*	TABLES Insurance_NoUnknowns / Missing;*/
	TABLES Insurance_logreg / Missing;
	TABLES Dispo_Simple / Missing;
	TITLE "2016-2021 Visits for WRA - Checking for blank values";
	RUN;
PROC FREQ data=pregallyears;
	TABLES Visit_Year / Missing;
	TABLES Age_Group / Missing;
	TABLES Race_Nounknowns / Missing;
	TABLES Ethnicity_Nounknowns / Missing;
	TABLES County_Type / Missing;
/*	TABLES Insurance_NoUnknowns / Missing;*/
	TABLES Insurance_logreg / Missing;
	TABLES Dispo_Simple / Missing;
	TITLE '2016-2021 Pregnancy-Associated Visits - Checking for blank values';
	RUN;

/*ADJUSTED ODDS RATIOS*/

ods graphics on;
/*odds that an ED Visit will be pregnancy-associated (outcome = pregnancy, exposures are the covariates)*/
PROC LOGISTIC data=ncAllYears descending plots(only)=oddsratio (type=horizontalstat);/*Logistic regression with Year covariate, excludes 2016*/
	CLASS Visit_Year(REF='2016') Age_Group(REF="20-24 years") Race_Nounknowns Ethnicity_Nounknowns County_Type Insurance_NoUnknowns(REF="Non-Medicaid");
	MODEL Pregnancy_Associated = Visit_Year Age_Group Race_Nounknowns Ethnicity_Nounknowns County_Type Insurance_NoUnknowns;
	TITLE 'Adjusted Odds Ratios for an ED Visit being pregnancy-associated 2016-2021';
	RUN; 

ods graphics off;	

/*The odds that an ED Visit will result in admission based on whether pregnancy related*/
/*Create admission yes/no variable*/
DATA ncAllYears;
    SET ncAllYears;
	LENGTH Dispo_Admit $ 4;
	IF Dispo_Simple = 'Admitted' THEN Dispo_Admit = 'Yes';
	ELSE IF Dispo_Simple = 'Transfer to Another Hospital' THEN Dispo_Admit = 'Yes';
	ELSE IF (Dispo_Simple ~= 'Admitted' OR 'Transfer to Another Hospital')  THEN Dispo_Admit = 'No';
	RUN;
	PROC FREQ data=ncAllYears;
		TABLES Dispo_Admit;
		TITLE '2017-2020 Disposition All Visits for WRA';
		RUN;
DATA ncallyears_admit;
    SET ncallyears;
	LENGTH Dispo_Admit $ 4;
	IF Dispo_Simple = 'Admitted' THEN Dispo_Admit = 'Yes';
	ELSE IF Dispo_Simple = 'Transfer to Another Hospital' THEN Dispo_Admit = 'Yes';
	ELSE IF (Dispo_Simple ~= 'Admitted' OR 'Transfer to Another Hospital')  THEN Dispo_Admit = 'No';
	RUN;
DATA pregallyears_admit;
    SET pregallyears;
	LENGTH Dispo_Admit $ 4;
	IF Dispo_Simple = 'Admitted' THEN Dispo_Admit = 'Yes';
	ELSE IF Dispo_Simple = 'Transfer to Another Hospital' THEN Dispo_Admit = 'Yes';
	ELSE IF (Dispo_Simple ~= 'Admitted' OR 'Transfer to Another Hospital')  THEN Dispo_Admit = 'No';
	RUN;

/*Analyze the odds that an admission would be pregnancy-associated
	outcome - admission or not
	exposure - pregnancy-associated or not
	covariates - all the other things that were independently associated (so maybe not visit year)*/
ods graphics on;

PROC LOGISTIC data=ncAllYears descending plots(only)=oddsratio;/*Logistic regression for odds that an admission is pregnancy-related, excludes 2016*/
	CLASS Visit_Year(REF='2016') Age_Group(REF="20-24 years") Race_Nounknowns Ethnicity_Nounknowns County_Type Insurance_logreg(REF="Medicaid") Pregnancy_Associated (REF='No');
	MODEL Dispo_Admit = Visit_Year Age_Group Race_Nounknowns Ethnicity_Nounknowns County_Type Insurance_logreg Pregnancy_Associated;
	TITLE "2016-2021 Modeling Admissions from ED";
	RUN;

ods graphics off;	

/*the rest of this doesn't have to be in the code I publish
C
H
A
R
T
S
*/
PROC SGPLOT data = pregallyears pctlevel=graph noautolegend;
	vbar Age_Group / stat=freq;
	TITLE "Pregnancy-Associated ED Visits by Age Group";
	xaxis label='Age Group';
	yaxis grid;
	RUN;
	PROC SGPLOT data = pregNot2016 pctlevel=graph noautolegend;
	vbar Race_NoUnknowns / stat=percent group=Pregnancy_Associated;
	TITLE "Pregnancy-Associated ED Visits by Race (excluding 2016)";
	LABEL Race_NoUnknowns='Patient Race';
	RUN;
	PROC SGPLOT data = pregNot2016 pctlevel=graph noautolegend;
	vbar Ethnicity_NoUnknowns / stat=percent group=Pregnancy_Associated;
	TITLE "Pregnancy-Associated ED Visits by Ethnicity (excluding 2016)";
	LABEL Ethnicity_NoUnknowns='Patient Ethnicity';
	RUN;
	PROC SGPLOT data = pregallyears pctlevel=graph noautolegend;
	vbar County_Type / stat=percent group=Pregnancy_Associated;
	TITLE "Pregnancy-Associated ED Visits by County Type";
	LABEL County_Type='Patient County of Residence';
	RUN;
	PROC SGPLOT data = pregallyears_admit pctlevel=graph noautolegend;
	vbar Dispo_Simple / stat=percent group=Pregnancy_Associated;
	TITLE "Pregnancy-Associated ED Visit Disposition";
	LABEL Dispo_Simple='Disposition';
	RUN;

PROC GCHART data = pregallyears;
	pie Insurance_Nounknowns / type=percent;
	TITLE "Pregnancy-Associated ED Visits by Insurance Payer";
	LABEL Insurance_Nounknowns='Insurance Payer';
	RUN;
PROC GCHART data = pregallyears;
	pie Insurance_logreg / type=percent;
	TITLE "Pregnancy-Associated ED Visits by Insurance Payer";
	LABEL Insurance_logreg='Insurance Payer';
	RUN;
	
	PROC GCHART data=pregallyears_admit;
	pie Dispo_Admit / type=percent;
	TITLE "Pregnancy-Associated ED Visits ending in an Admission 2016-2020";
	RUN;
	PROC GCHART data=ncallyears_admit;
	pie Dispo_Admit / type=percent;
	TITLE "All ED Visits for WRA ending in an Admission 2016-2020";
	RUN;







proc gchart data=pregallyears;
vbar Pregnancy_Associated / discrete type=percent group=Visit_Year subgroup=Insurance_NoUnknowns;
title 'Pregnancy-Associated ED Visits by Visit Insurance Payer';
run;

proc gchart data=pregallyears;
vbar Pregnancy_Associated / discrete group=Insurance_NoUnknowns;
run;
proc freq data=pregallyears;
table Insurance_NoUnknowns / Missing;
run;

proc gchart data=ncallyears;
vbar Pregnancy_Associated / discrete group=County_Type;
run;






proc sgplot data=pregallyears pctlevel=graph ;
	xaxis label='Year';
	yaxis label='Count';
	vbar Visit_Year / Group=Race_Nounknowns;
	run;

proc sgplot data=pregallyears pctlevel=graph ;
	xaxis label='Year';
	yaxis label='Proportion';
	vbar Race_Nounknowns / Group=Insurance_Nounknowns;
	run;

proc sgplot data=pregallyears pctlevel=graph;
	xaxis label='Year';
	yaxis label='Proportion';
	vbar Visit_Year / Group=Age_Group;
	run;






%LET _CLIENTTASKLABEL=;
%LET _CLIENTPROCESSFLOWNAME=;
%LET _CLIENTPROJECTPATH=;
%LET _CLIENTPROJECTPATHHOST=;
%LET _CLIENTPROJECTNAME=;
%LET _SASPROGRAMFILE=;
%LET _SASPROGRAMFILEHOST=;

;*';*";*/;quit;run;
ODS _ALL_ CLOSE;
