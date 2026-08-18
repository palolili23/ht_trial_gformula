/* Caller for the %smoking macro defined verbatim in 01_sas_macro/stroke.sas
   (lines 87-101). This is the "Current to former smoker" intervention used by
   %let interv6 in stroke.sas -- invoked by the external %gformula() engine via
   intusermacro1 = smoking. smoke_cig2 codes: 1 = never, 2 = former, 3 = current.

   As with %bp_drop / %bp_drop2 (t003/t004), %gformula isn't available to run
   standalone, so this bundle drives %smoking directly against synthetic
   smoking-status records covering all three codes, to exercise the actual
   "set current smokers to former" recoding logic exactly as authored upstream.
   &time stands in for the macro variable the %gformula() engine sets per
   simulated timepoint (stroke.sas's own time = years argument), used here as
   the array subscript into ssmoke_cig2[]/intervenedk[]. */

%let time = 1;

%macro smoking;
if smoke_cig2 ne 3 then do;
new_smoke = smoke_cig2;
end;
   if smoke_cig2 = 3 then do;
          new_smoke = 2;
          smoke_cig2 = new_smoke;
          smoke_totinterv = smoke_totinterv +1;
              intervened = 1;
              intervenedk[&time] =1;
              totinterv = totinterv+1;
  end;
  ssmoke_cig2[&time] = new_smoke;

%mend;

data smoking_demo;
  array ssmoke_cig2[4] ssmoke_cig2_1-ssmoke_cig2_4;
  array intervenedk[4] intervenedk1-intervenedk4;
  input id smoke_cig2;
  smoke_totinterv = 0;
  intervened = 0;
  totinterv = 0;
  %smoking;
  datalines;
1 1
2 2
3 3
4 3
5 1
6 3
7 2
8 3
;
run;

proc print data = smoking_demo noobs;
  var id smoke_cig2 new_smoke intervened smoke_totinterv;
run;

proc freq data = smoking_demo;
  tables smoke_cig2 intervened;
run;
