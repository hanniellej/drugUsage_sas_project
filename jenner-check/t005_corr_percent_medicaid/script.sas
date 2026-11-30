DATA reimbursedAmountData;
set work.sdued2017;
keep totalamountreimbursed medicaidamountreimbursed nonmedicaidamountreimbursed;
run;

DATA reimbursedAmountData2;
set reimbursedAmountData;
percentMedicaidReimbursed = .;
if missing(totalamountreimbursed) then percentMedicaidReimbursed=.;
if not missing(totalamountreimbursed) then percentMedicaidReimbursed = (medicaidamountreimbursed/totalamountreimbursed) * 100;
run;

title 'Correlation Analysis';
proc corr data=reimbursedAmountData2 pearson;
var totalamountreimbursed percentMedicaidReimbursed;
where totalamountreimbursed ~= . and percentMedicaidReimbursed ~= .;
run;
