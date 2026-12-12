libname Projet ".";

data Alcool_D_Q1;
set Projet.log;

proc logistic data = Alcool_D_Q1 descending;
model classe5 = r2 clage us5a_1 us5a_2 us5a_3 r12 r13 r14;
output out = Alcool_pred pred = classe_pred;
title 'Logistic regression';
run;
