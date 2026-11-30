data drugUtilisation;
set work.sdued2017 ;
run;
proc freq data=drugUtilisation order=freq ;
title' Descriptive statistics for suppression of drug used in 2017';
tables suppressionused;
run;
