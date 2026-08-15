/* Adapted from "Vix Modelling.sas" (hwo0/CBoE-Vix-Modelling), Part 1, Sub Task 2 Step 1.
   Exercises the PROC IML delta-K / contribution-by-strike computation exactly as
   written in the original (dk boundary rules for first/last row and same-tau runs,
   then the CBOE contribution formula). near_MQ here is a small hand-built table
   shaped like the mid-quote table the earlier steps of the pipeline produce,
   substituting for the original's dependency on the /home/Project/*.csv import. */

data near_MQ;
	input date :date9. tau Ki K0 call r put F MQ;
	format date date9.;
	datalines;
02JAN2014 9 1800 1840 45.20 0.0007 8.10 1828.35 8.10
02JAN2014 9 1820 1840 28.65 0.0007 15.40 1828.35 15.40
02JAN2014 9 1840 1840 22.13 0.0007 22.13 1828.35 22.13
02JAN2014 9 1860 1840 8.10 0.0007 45.55 1828.35 45.55
03JAN2014 9 1800 1840 41.80 0.0007 9.55 1828.40 9.55
03JAN2014 9 1820 1840 26.10 0.0007 17.70 1828.40 17.70
03JAN2014 9 1840 1840 22.30 0.0007 22.30 1828.40 22.30
03JAN2014 9 1860 1840 7.05 0.0007 47.90 1828.40 47.90
;
run;

/* STEP 1: find delta K, convert tau to year, and compute the contribution-by-strike */
proc iml;
use near_MQ;
read all var {date} into date;
read all var {tau} into tau;
read all var {Ki} into Ki;
read all var {K0} into K0;
read all var {call} into call;
read all var {put} into put;
read all var {r} into r;
read all var {F} into F;
read all var {MQ} into MQ;

dk = j(nrow(tau),1,.);  /*create empty array according to rows of tau*/
do i=2 to nrow(tau)-1;  /*start from row 2*/

dk[1]=abs(ki[2]-ki[1]); /*define 1st row*/
dk[nrow(tau)]= abs(ki[nrow(tau)-1]-ki[nrow(tau)]); /*define last row*/

if tau[i-1]^=tau[i] then /*define first row of new tau*/
dk[i]=abs(ki[i+1]-ki[i]);

if tau[i+1]^=tau[i] then /*define last row of current tau*/
dk[i]=abs(ki[i-1]-ki[i]);

if tau[i-1]= tau[i] && tau[i]=tau[i+1] then /*define middle rows with same tau*/
dk[i]=abs((ki[i+1]-ki[i-1])/2);
end;

/*Define T - change tau to year (tau/365) */
T = j(nrow(tau),1,.);
do i=1 to nrow(tau);
T[i] = tau[i]/365;
end;

/* Contribution by strike */
contribution = j(nrow(tau),1,.);
do i=1 to nrow(tau);
contribution[i] = (dk[i] / (Ki[i]**2)) * (exp(r[i]*tau[i]/365)) * MQ[i];
end;

CREATE nearterm var {date tau T Ki K0 call put r F MQ dk contribution};
append;
close nearterm;
quit;

proc print data = nearterm;
title "Near-Term Options with delta K & contribution";
run;
