/* Adapted from 01_sas_macro/stroke.sas (lines 1-29 of the upstream script).
   Upstream reads from a private network share:
     %include 'V:\Uitwissel\Paloma\HT trial\gformula\gformula3.sas';
     libname rose 'V:\Uitwissel\Paloma\HT trial\gformula\stroke\sbp_smoke';
     PROC IMPORT ... DATAFILE= "V:\...\ht_trial_stroke.csv"
   That data is the Rotterdam Study cohort, which is privacy-restricted and not
   redistributable (see upstream README) -- so the PROC IMPORT is replaced here
   with an inline DATA step reading the same column layout the downstream
   %gformula() call in stroke.sas references (id, years, stroke_plr, dead_plr,
   combined_plr, cens, sbp, smoke_cig2, and the fixed covariates), built from
   a small synthetic panel. The %include of the external gformula3.sas macro
   library (not part of this repo) is dropped -- this bundle exercises the
   data-loading + diagnostic portion that IS entirely this repo's own code.
   The %gformula() Monte-Carlo simulation call itself is exercised in this
   repo's stroke.sas but depends on that external macro. */

libname rose (work);

data rstrial;
  input id years age_0 age_sq sex apoe_cat_1 education_1 education_2
        education_3 education_4 hd_prev_cat_1 diab_prev_cat_1
        sbp_bl sbp_sq sbp_cub sbp smoke_cig2 oh_cat bmi chol_cat ht_drug
        diab_v hd_v cancer_v dem_v stroke_plr dead_plr combined_plr cens;
  datalines;
1 0 68 4624 1 0 0 1 0 0 0 0 132 17424 2299968 132 1 1 24.1 1 0 0 0 0 0 0 0 0 0
1 6 68 4624 1 0 0 1 0 0 0 0 132 17424 2299968 129 1 1 24.5 1 0 0 0 0 0 0 0 0 0
1 10 68 4624 1 0 0 1 0 0 0 0 132 17424 2299968 135 1 1 24.9 1 0 0 0 0 0 0 0 0 0
1 15 68 4624 1 0 0 1 0 0 0 0 132 17424 2299968 138 2 1 25.2 2 1 0 0 0 0 0 0 0 0
2 0 74 5476 0 1 1 0 0 0 0 0 148 21904 3241792 148 2 0 27.3 2 1 0 0 0 0 0 0 0 0
2 6 74 5476 0 1 1 0 0 0 0 0 148 21904 3241792 151 2 0 27.9 2 1 0 0 0 0 1 0 1 0
2 10 74 5476 0 1 1 0 0 0 0 0 148 21904 3241792 0 0 0 0 0 0 0 0 0 0 0 1 0 1 0
2 15 74 5476 0 1 1 0 0 0 0 0 148 21904 3241792 0 0 0 0 0 0 0 0 0 0 0 1 0 1 0
3 0 61 3721 1 0 0 0 1 0 1 0 118 13924 1643032 118 3 1 22.8 1 0 0 1 0 0 0 0 0 0
3 6 61 3721 1 0 0 0 1 0 1 0 118 13924 1643032 121 2 1 23.0 1 0 0 1 0 0 0 0 0 0
3 10 61 3721 1 0 0 0 1 0 1 0 118 13924 1643032 124 2 1 23.4 1 0 0 1 0 0 0 0 0 0
3 15 61 3721 1 0 0 0 1 0 1 0 118 13924 1643032 126 2 1 23.9 1 0 0 1 0 0 0 0 0 0
4 0 79 6241 0 0 0 0 0 1 0 1 156 24336 3796416 156 1 0 29.5 2 1 1 0 0 0 0 0 0 0
4 6 79 6241 0 0 0 0 0 1 0 1 156 24336 3796416 0 0 0 0 0 0 0 0 0 0 0 0 1 1 0
5 0 66 4356 1 1 0 1 0 0 0 0 141 19881 2803221 141 3 1 26.0 1 0 0 0 0 0 0 0 0 0
5 6 66 4356 1 1 0 1 0 0 0 0 141 19881 2803221 137 3 1 26.3 1 0 0 0 0 0 0 0 0 0
5 10 66 4356 1 1 0 1 0 0 0 0 141 19881 2803221 133 2 1 26.1 1 0 0 0 0 0 0 0 0 0
5 15 66 4356 1 1 0 1 0 0 0 0 141 19881 2803221 130 2 1 25.8 1 0 0 0 0 0 0 0 0 1
6 0 71 5041 0 0 1 0 0 0 0 1 127 16129 2048383 127 1 1 25.4 1 0 0 0 0 0 0 0 0 0
6 6 71 5041 0 0 1 0 0 0 0 1 127 16129 2048383 130 1 1 25.9 1 0 0 0 0 0 0 0 0 0
6 10 71 5041 0 0 1 0 0 0 0 1 127 16129 2048383 133 1 1 26.4 2 0 0 0 0 0 0 0 0 0
6 15 71 5041 0 0 1 0 0 0 0 1 127 16129 2048383 136 1 1 26.8 2 1 0 0 0 0 0 0 0 0
;
run;

proc contents data = rstrial;
run;

data rose.dates_sim;
set rstrial;
run;

data dates_sim;
set rose.dates_sim;
run;

proc contents data = dates_sim; run;


proc freq data = dates_sim;
tables stroke_plr dead_plr combined_plr cens;
run;
