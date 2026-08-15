/* Adapted from "Vix Modelling.sas" (hwo0/CBoE-Vix-Modelling), Part 1, Sub Tasks 3-4.
   Exercises the CBOE volatility aggregation (SUM of per-strike contributions,
   the near/next-term variance formula) and the final VIX combination formula
   exactly as written in the original. nearterm/nextterm here are small
   hand-built tables shaped like the PROC IML contribution output the earlier
   pipeline steps produce, standing in for the original CSV-driven chain. */

data nearterm;
	input date :date9. tau T r K0 F dk contribution;
	format date date9.;
	datalines;
02JAN2014 9 0.0246575342 0.0007 1840 1828.35 20 0.0000500009
02JAN2014 9 0.0246575342 0.0007 1840 1828.35 20 0.0000929855
02JAN2014 9 0.0246575342 0.0007 1840 1828.35 20 0.0001307324
02JAN2014 9 0.0246575342 0.0007 1840 1828.35 20 0.0002633298
;
run;

data nextterm;
	input date :date9. tau T r K0 F dk contribution;
	format date date9.;
	datalines;
02JAN2014 30 0.0821917808 0.0009 1840 1832.10 20 0.0000410312
02JAN2014 30 0.0821917808 0.0009 1840 1832.10 20 0.0000721455
02JAN2014 30 0.0821917808 0.0009 1840 1832.10 20 0.0001098216
02JAN2014 30 0.0821917808 0.0009 1840 1832.10 20 0.0002145981
;
run;

/* Volatility for Near-Term Options */
proc sql;
CREATE TABLE near_vol AS
SELECT date, tau, T, F, K0,
sum(contribution) AS Contrib_Sum,
(2/T) * sum(contribution) - (1/T) * ((F/K0)-1)**2 AS Volatility
FROM nearterm
GROUP BY date, tau, T, F, K0;
quit;

proc print data = near_vol;
title "Volatility of Near-Term Options";
run;

/* Volatility for Next-Term Options */
proc sql;
CREATE TABLE next_vol AS
SELECT date, tau, T, F, K0,
sum(contribution) AS Contrib_Sum,
(2/T) * sum(contribution) - (1/T) * ((F/K0)-1)**2 AS Volatility
FROM nextterm
GROUP BY date, tau, T, F, K0;
quit;

proc print data = next_vol;
title "Volatility of Next-Term Options";
run;

/* Combine near-term and next-term volatility */
proc sql;
CREATE TABLE OPTIONS AS
SELECT x.date, x.T AS T1, x.Volatility AS VOL1, y.T AS T2, y.volatility AS VOL2
FROM near_vol x INNER JOIN next_vol y
ON x.date = y.date;
quit;

proc print data = OPTIONS;
title "Volatility of all Options";
run;

/* Apply the CBOE formula to calculate VIX value */
data VIX;
set OPTIONS;
VIX=100*sqrt((T1*VOL1*((T2-30/365)/(T2-T1))+T2*VOL2*((30/365-T1)/(T2-T1)))*(365/30));
run;

proc print data = VIX;
var date VIX;
format VIX 7.2; /*Round VIX to 2 decimal places*/
title "VIX of options";
run;
