data drugUtilisation;
set work.sdued2017 ;
run;
proc means data=drugUtilisation ;
title' Descriptive statistics of Number of Drug Prescription in 2017 group by utilization Type ';
class utilizationtype;
var numberofprescriptions;
run;
