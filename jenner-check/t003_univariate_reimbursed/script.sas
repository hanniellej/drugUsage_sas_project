data drugUtilisation;
set work.sdued2017 ;
run;
proc univariate data=drugUtilisation ;
title' Descriptive Statistics  for the Total Amount of Money Reimbursed for Drug in 2017 ';
ods select BasicMeasures;
var totalamountreimbursed;
where totalamountreimbursed~=.;
run;
