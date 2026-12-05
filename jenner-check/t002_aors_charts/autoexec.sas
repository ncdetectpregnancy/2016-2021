options obs=100; /* cap input rows for the captured run */
/* mock stand-in for the cleaned NC DETECT datasets that script 2 leaves in WORK */
proc format;
	value Pregnancy_Associatedf 0="No" 1="Yes";
run;
data ncallyears;
	length Visit_Year $ 4 Age_Group $ 11 Race_Nounknowns $ 30 Ethnicity_Nounknowns $ 24
		Insurance_NoUnknowns $ 30 Insurance_logreg $ 30 Dispo_Simple $ 40 County_Type $ 8;
	x = 12345;
	do i = 1 to 96;
		x = mod(x * 1103515245 + 12345, 2147483648); u1 = x / 2147483648;
		x = mod(x * 1103515245 + 12345, 2147483648); u2 = x / 2147483648;
		x = mod(x * 1103515245 + 12345, 2147483648); u3 = x / 2147483648;
		Visit_Year = put(2016 + mod(i * 5, 6), 4.);
		a = mod(i * 7 + floor(i / 5), 6);
		Age_Group = scan('15-19 years|20-24 years|25-29 years|30-34 years|35-39 years|40-44 years', a + 1, '|');
		Race_Nounknowns = scan('White|Black or African American|Asian & Pacific Islander|Other|White|American Indian|Black or African American', mod(i * 3 + floor(i / 4), 7) + 1, '|');
		Ethnicity_Nounknowns = scan('Not of Hispanic Origin|Hispanic Origin|Not of Hispanic Origin|Not of Hispanic Origin', mod(i * 11 + floor(i / 3), 4) + 1, '|');
		County_Type = scan('Urban|Rural|Urban|Suburban|Rural', mod(i * 13 + floor(i / 6), 5) + 1, '|');
		k = mod(i * 17 + floor(i / 7), 6);
		Insurance_logreg = scan('Medicaid|Private|Self-pay|Non-Medicaid Government Payer|Other|Medicaid', k + 1, '|');
		if Insurance_logreg = 'Medicaid' then Insurance_NoUnknowns = 'Medicaid';
		else Insurance_NoUnknowns = 'Non-Medicaid';
		Dispo_Simple = scan('Discharged|Admitted|Discharged|Observation|Transfer to Another Hospital|Left AMA or Without Being Seen|Discharged|Admitted|Died', floor(u1 * 9) + 1, '|');
		Pregnancy_Associated = (u2 < 0.4);
		output;
	end;
	drop i a k x u1 u2 u3;
	format Pregnancy_Associated Pregnancy_Associatedf.;
run;
data pregallyears;
	set ncallyears;
	if Pregnancy_Associated = 1;
run;
data pregNot2016;
	set pregallyears;
	if Visit_Year > 2016;
run;
