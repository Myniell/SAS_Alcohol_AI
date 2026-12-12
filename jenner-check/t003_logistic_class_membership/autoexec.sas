/* cap input rows for the captured run */
options obs=100;
/* mock input standing in for Projet.log (one row per respondent, classe5 = cluster-5 membership) */
libname Projet ".";
data Projet.log;
  do i = 1 to 80;
    r2 = 1 + mod(i,2);
    clage = 1 + mod(i,3);
    us5a_1 = 1 + mod(i*2,5); us5a_2 = 1 + mod(i*3,5); us5a_3 = 1 + mod(i,5);
    r12 = 1 + mod(i*5,6); r13 = 1 + mod(i,3); r14 = 1 + mod(i*7,2);
    classe5 = (mod(i*i + 3*us5a_3 + r2, 7) < 3);
    output;
  end;
  drop i;
run;
