/* Adapted from "Vix Modelling.sas" (hwo0/CBoE-Vix-Modelling), Part 3 "For Fun!" section.
   Exercises the alternate index-value formula that substitutes At-the-Money
   implied volatility into the CBOE VIX combination formula (VOL terms
   squared, unlike the primary VIX calc) exactly as the original computes it.
   ATM_IV_SPX here is a small hand-built table shaped like the Newton-Raphson
   solver's output from earlier in the pipeline, standing in for the
   original's CSV-driven chain. */

data ATM_IV_SPX;
	input date :date9. tau T implied_volatility;
	format date date9.;
	datalines;
02JAN2014 9 0.0246575342 0.2154
02JAN2014 30 0.0821917808 0.2087
03JAN2014 9 0.0246575342 0.2201
03JAN2014 30 0.0821917808 0.2119
;
run;

/* Split At-the-Money implied volatility into near term (tau<23) */
proc sql;
CREATE TABLE IV_near AS
SELECT * FROM ATM_IV_SPX
WHERE tau <23;
quit;

proc print data = IV_near;
TITLE "ATM Implied Volatility - Near Term";
run;

/* Split At-the-Money implied volatility into next term (tau>23) */
proc sql;
CREATE TABLE IV_next AS
SELECT * FROM ATM_IV_SPX
WHERE tau >23;
quit;

proc print data = IV_next;
TITLE "ATM Implied Volatility - Next Term";
run;

proc sql;
CREATE TABLE OPTIONS_IV AS
SELECT x.date, x.T AS T1, x.Implied_Volatility AS VOL1, y.T AS T2, y.Implied_volatility AS VOL2
FROM IV_near x INNER JOIN IV_next y
ON x.date = y.date;
quit;

proc print data = OPTIONS_IV;
run;

/* Apply formula to calculate the index value with At-the-Money implied volatility */
data IV;
set OPTIONS_IV;
IV=100*sqrt((T1*VOL1**2*((T2-30/365)/(T2-T1))+T2*VOL2**2*((30/365-T1)/(T2-T1)))*(365/30));
run;

proc print data = IV;
var date IV;
format IV 7.2; /*Round VIX to 2 decimal places*/
title "Index Value calculated with At-The-Money Implied Volatility";
run;
