/* Adapted from "Vix Modelling.sas" (hwo0/CBoE-Vix-Modelling), Part 1, Steps 1-2.
   Original reads /home/Project/option(Jan2014-Feb2014).csv via PROC IMPORT;
   here the same shape (date, tau, K, r, call_option_price, put_option_price, S)
   is supplied inline so the forward-index-price logic runs standalone. */

data spx;
	input date :date9. tau K r call_option_price put_option_price S;
	format date date9.;
	datalines;
02JAN2014 9 1800 0.0007 45.20 8.10 1831.98
02JAN2014 9 1820 0.0007 28.65 15.40 1831.98
02JAN2014 9 1840 0.0007 16.30 27.95 1831.98
02JAN2014 9 1860 0.0007 8.10 45.55 1831.98
02JAN2014 30 1800 0.0009 62.10 22.30 1831.98
02JAN2014 30 1820 0.0009 48.55 32.60 1831.98
02JAN2014 30 1840 0.0009 36.90 44.80 1831.98
02JAN2014 30 1860 0.0009 27.20 58.95 1831.98
03JAN2014 9 1800 0.0007 41.80 9.55 1826.25
03JAN2014 9 1820 0.0007 26.10 17.70 1826.25
03JAN2014 9 1840 0.0007 14.55 30.05 1826.25
03JAN2014 9 1860 0.0007 7.05 47.90 1826.25
03JAN2014 30 1800 0.0009 58.40 24.90 1826.25
03JAN2014 30 1820 0.0009 45.15 35.55 1826.25
03JAN2014 30 1840 0.0009 33.80 48.10 1826.25
03JAN2014 30 1860 0.0009 24.60 62.75 1826.25
;
run;

/* STEP 1: absolute call/put difference and forward index price F */
data spx;
set spx;
abs_diff = abs(call_option_price - put_option_price);
F = K + exp(r*tau/365) * (call_option_price - put_option_price);
run;

proc print data = spx (obs=10);
run;

/* STEP 2: identify the forward index price (F) with the minimum abs_diff per date/tau */
proc sql;
CREATE TABLE F_spx AS
SELECT * FROM spx
GROUP BY date, tau
HAVING abs_diff = min(abs_diff);
quit;

proc print data = F_spx;
title "Options with F";
run;
