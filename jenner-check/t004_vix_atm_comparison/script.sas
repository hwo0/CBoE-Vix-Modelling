/* Adapted from "Vix Modelling.sas" (hwo0/CBoE-Vix-Modelling), Part 3.
   Exercises the VIX-vs-implied-volatility comparison: a UNION of near/next
   term volatility tables, a join against at-the-money implied vol, then
   PROC MEANS and PROC REG on the resulting difference series, exactly as
   the original script computes them. The near_vol/next_vol/ATM_IV_SPX
   inputs are small hand-built tables shaped like the earlier pipeline's
   outputs, standing in for the original's CSV-driven chain. */

data near_vol;
	input date :date9. tau T F K0 Contrib_Sum Volatility;
	format date date9.;
	datalines;
02JAN2014 9 0.0246575342 1828.35 1840 0.0005370486 0.0419348108
03JAN2014 9 0.0246575342 1828.40 1840 0.0005620112 0.0438712034
;
run;

data next_vol;
	input date :date9. tau T F K0 Contrib_Sum Volatility;
	format date date9.;
	datalines;
02JAN2014 30 0.0821917808 1832.10 1840 0.0004375964 0.0104238993
03JAN2014 30 0.0821917808 1832.55 1840 0.0004512207 0.0107601321
;
run;

data ATM_IV_SPX;
	input date :date9. tau implied_volatility;
	format date date9.;
	datalines;
02JAN2014 9 0.2154
02JAN2014 30 0.2087
03JAN2014 9 0.2201
03JAN2014 30 0.2119
;
run;

/* Combine near-term and next-term VIX volatility into one table.
   ORDER BY added here (not present in the original) purely so this bundle's
   captured PROC PRINT is deterministic across runs -- UNION row order is not
   guaranteed by SQL and doesn't affect any of the comparison logic below. */
proc sql;
create table combine_VIX_vol as
select *
from near_vol
UNION
select *
from next_vol
ORDER BY date, tau;
quit;

proc print data = combine_VIX_vol;
title "Near & Next-Term Vix Volatility";
run;

/* Compare VIX volatility against at-the-money implied volatility */
proc sql;
CREATE TABLE Difference AS
SELECT v.date, v.tau, sqrt(v.Volatility) AS VIX_Vol, a.Implied_Volatility AS ATM_IV,
sqrt(v.Volatility) - a.Implied_Volatility AS Difference
FROM combine_VIX_vol v INNER JOIN ATM_IV_SPX a
ON v.date = a.date AND v.tau = a.tau;
quit;

proc print data = Difference;
title "Difference between VIX Volatility & At-the-Money Implied Volatility";
run;

/* Compare statistics of VIX volatility and At-the-Money implied volatility */
proc means data = difference mean var;
title "Mean & Variance comparison";
run;

/* Regression analysis on VIX volatility and At-the-Money implied volatility */
proc reg data = difference;
model VIX_Vol = ATM_IV;
run;
quit;
