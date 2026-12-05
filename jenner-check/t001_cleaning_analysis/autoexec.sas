options obs=100; /* cap input rows for the captured run */
/* mock extract standing in for the NC DETECT data the script reads from its network drive */
libname wra '.';
libname preg '.';
data work._mock;
	length Visit_Year $ 4 Age_Group $ 11 RaceDescription $ 16 EthnicityDescription $ 24 InsuranceText $ 20 DispositionText $ 100 County_Type $ 8;
	do i = 1 to 96;
		Visit_Year = put(2016 + mod(i, 6), 4.);
		age = 15 + mod(i * 7, 30);
		if age >= 15 and age < 20 then Age_Group = "15-19 years";
		else if age < 25 then Age_Group = "20-24 years";
		else if age < 30 then Age_Group = "25-29 years";
		else if age < 35 then Age_Group = "30-34 years";
		else if age < 40 then Age_Group = "35-39 years";
		else Age_Group = "40-44 years";
		RaceDescription = scan('Unknown|African|American Indian|Asian|Black|White|Pacific Islander|Other|White|Black or African|White', mod(i * 5, 11) + 1, '|');
		EthnicityDescription = scan('Unknown|Hispanic|Not of Hispanic Origin|Not of Hispanic Origin', mod(i * 3, 4) + 1, '|');
		InsuranceText = scan('Unknown|Insurance Co.|Medicaid|Medicare|Self-pay|Other|Medicaid|Medicaid', mod(i * 3, 8) + 1, '|');
		DispositionText = scan('Unknown|Discharged to home or self-care (routine discharge)|Admitted to hospital floor bed|Died|Other|Transferred/discharged to another short-term general hospital|Left without advice, before triage and registration', mod(i * 5, 7) + 1, '|');
		County_Type = scan('Urban|Rural|Urban|Suburban', mod(i, 4) + 1, '|');
		Pregnancy_Associated = (mod(i, 4) = 0 or mod(i, 7) = 3);
		output;
	end;
	drop i;
run;
data wra.ncallyears; set work._mock; run;
data preg.pregallyears; set work._mock; if Pregnancy_Associated = 1; run;
