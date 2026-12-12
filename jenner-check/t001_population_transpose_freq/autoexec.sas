/* cap input rows for the captured run */
options obs=100;
/* mock input standing in for Projet.don2: one row per respondent x question (var/item/value) */
libname Projet ".";
data Projet.don2;
  length var $ 6;
  item = .;
  do nuq=1 to 12;
    var='R2';  value = 1 + mod(nuq,2); output;
    var='R3';  value = 20 + mod(nuq*7,45); output;
    var='R5';  value = 1 + mod(nuq*3,7); output;
    var='R12'; value = 1 + mod(nuq,5); output;
    var='R13'; value = 1 + mod(nuq,3); output;
    var='R14'; value = 1 + mod(nuq,2); output;
    var='Cognac'; value = 1 + (nuq > 8); output;
    var='R6'; item=1; value = 1 + mod(nuq*2 + floor(nuq/4),5); output;
    item = .;
  end;
run;
