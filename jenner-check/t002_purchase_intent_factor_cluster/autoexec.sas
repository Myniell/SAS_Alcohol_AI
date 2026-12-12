/* cap input rows for the captured run */
options obs=100;
/* mock input standing in for Alcool_A_Q3 (the wide table built by the first half of Projet.sas) */
data Alcool_A_Q3;
  array ia1_[40] ia1_1-ia1_40;
  seed = 20240;
  do nuq = 1 to 60;
    R2 = 1 + mod(nuq,2);
    R5 = 1 + mod(nuq*3,7);
    Age_group = 20 + 15*mod(nuq,3);
    us5a_1 = 1 + mod(nuq,5); us5a_2 = 1 + mod(nuq*2,5); us5a_3 = 1 + mod(nuq*3,5);
    g = mod(nuq,4);
    do k = 1 to 40;
      base = 1 + mod(nuq*k + k*k + g*(k>20)*2, 5);
      ia1_[k] = base;
    end;
    output;
  end;
  drop seed g k base;
run;
