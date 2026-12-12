libname Projet ".";
/*----------------------------------------------------------------------------------------------------------------------------------------*/
/* A : Descriptif de la population */
/* Question 1 */
/* 1. Avec une proc transpose, créer la table de données qui aura les variables suivantes: */
/*----------------------------------------------------------------------------------------------------------------------------------------*/
data alcool;
set Projet.don2;
rename r2 = R2 r3 = R3 r5 = R5 r12 = R12 r13=R13 r14=R14 cognac=Cognac;
run;

data Alcool_keys;
   set alcool;
   length key $ 7; 
   key = ifc(missing(item), ' ', put(item, 2.));
   key = catx('_', var, key);
   drop var item;
run;

PROC SORT data = Alcool_keys SORTSEQ=linguistic
	(NUMERIC_COLLATION=ON);
BY nuq key;
run; 

PROC TRANSPOSE data = Alcool_keys out = Alcool_A_Q1 delimiter=_;
by nuq;
id key;
var value;
run;

/*----------------------------------------------------------------------------------------------------------------------------------------*/
/* Question 2*/
/* Appliquer le format approprié aux variables R2 et R5 Vous vous servirez des informations présentes dans la table excel pour déclarer ce 
format (proc format) et vous l’appliquerez à la table */
/*----------------------------------------------------------------------------------------------------------------------------------------*/

PROC FORMAT;
value segment_sex
1 = "Male"
2 = "Female"
;
run;

PROC FORMAT;
value segment_freq
1 = "Never"
2 = "Less often"
3 = "Once every 4 to 6 months"
4 = "Once every 2 or 3 months"
5 = "1 to 3 times per month"
6 = "1 to 4 times per week"
7 = "Almost every day or more often"
;
run;

data Alcool_A_Q2;
set Alcool_A_Q1;
Format R2 segment_sex.;
Format R5 segment_freq.;
run;

/*----------------------------------------------------------------------------------------------------------------------------------------*/
/* Question 3 */
/* 3. Créer une variable en classe d’âge (20-34 ; 35-49 ; 50-65) */
/*----------------------------------------------------------------------------------------------------------------------------------------*/

PROC FORMAT;
value segment_age_group
19<-34 = "20-34"
34<-49 = "35-49"
49<-65 = "50-65"
;
run;

data Alcool_A_Q3;
set Alcool_A_Q2;
Format Age_group segment_age_group.;
Age_group = R3;
run;

/*----------------------------------------------------------------------------------------------------------------------------------------*/
/* Question 4 */
/* 4. Quel est la répartition en âge, en sexe, en revenu, en statut marital et présence d’enfants */
/*----------------------------------------------------------------------------------------------------------------------------------------*/
/*
PROC FREQ data = Alcool_A_Q3;
tables Age_group*R2*R12*R13*R14
/chisq
;
title 'Distribution within clusters based on age groups';
run;
*/
PROC FREQ data = Alcool_A_Q3;
tables Age_group
/chisq
;
title 'Distribution by age group';
run;


PROC SGPLOT data = Alcool_A_Q3;
histogram R2 / binstart = 1 binwidth = 1;
xaxis label="Sex";
yaxis label="Percentage";
title 'Distribution by sex';
run;

PROC SGPLOT data = Alcool_A_Q3;
histogram R12 / binwidth = 1;
xaxis label="Income";
yaxis label="Percentage";
title 'Distribution by Household income';
run;

PROC SGPLOT data = Alcool_A_Q3;
histogram R13 / binwidth = 1;
xaxis label="Status";
yaxis label="Percentage";
title 'Distribution by Marital status';
run;

PROC SGPLOT data = Alcool_A_Q3;
histogram R14 / binwidth = 1;
xaxis label="Presence of children";
yaxis label="Percentage";
title 'Distribution by presence of children in the household';
run;

/*----------------------------------------------------------------------------------------------------------------------------------------*/
/* Question 5 */
/* 5. Descriptif des consommateurs de cognac (cognac=1 versus cognac=2)
/*----------------------------------------------------------------------------------------------------------------------------------------*/

PROC SGPLOT data = Alcool_A_Q3;
histogram Cognac / binwidth = 1;
xaxis label="Consumes or not alcohol";
yaxis label="Percentage";
title 'Distribution of cognac consumers';
run;

PROC FREQ data = Alcool_A_Q3;
tables Cognac
/chisq
;
title 'Distribution of cognac consumers (YES/NO)';
run;

/*----------------------------------------------------------------------------------------------------------------------------------------*/
/*a. Les hommes et les femmes consomment-ils de la même façon du cognac ? */
/*----------------------------------------------------------------------------------------------------------------------------------------*/
PROC SGPLOT data = Alcool_A_Q3;
histogram R6_1 / group = R2 transparency=0.5 showbins binwidth=1;
xaxis label = "How often do you drink Cognac?";
title 'Distribution of Cognac consumers based on sex';
run;

PROC FREQ data = Alcool_A_Q3;
tables R6_1*R2
/chisq
;
title 'Distribution of cognac consumers based on sex';
run;
/*----------------------------------------------------------------------------------------------------------------------------------------*/
/*b. Les personnes, hommes et femmes confondus, consomment-elles du cognac de façon identique en fonction de l’âge ? */
/*----------------------------------------------------------------------------------------------------------------------------------------*/

PROC SGPLOT data = Alcool_A_Q3;
histogram R6_1 / group = Age_group transparency=0.5 showbins binwidth=1;
xaxis label = "How often do you drink Cognac?";
title 'Distribution of Cognac consumers based on age groups';
run;

PROC FREQ data = Alcool_A_Q3;
tables R6_1*Age_group
/chisq
;
title 'Distribution of cognac consumers based on age groups';
run;

