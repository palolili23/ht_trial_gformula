/* Caller for the %bp_drop macro defined verbatim in 01_sas_macro/stroke.sas
   (lines 33-46). This macro is the "Drop 10%/20% of SBP if above 140" trial
   intervention used by intervention specs %let interv3 / %let interv4 in
   stroke.sas -- it is invoked by the external %gformula() Monte-Carlo engine
   (gformula3.sas, not part of this repo) once per simulated person-time
   record, via intusermacro1 = bp_drop(percent = 10). Inside that engine,
   &time is the macro variable driving stroke.sas's own %gformula(time = years, ...)
   argument -- a macro variable, not a data-step column -- used as the array
   subscript into ssbp[]/intervenedk[] for the current simulated timepoint.

   %gformula itself isn't available to run standalone, so this bundle exercises
   %bp_drop directly against a small set of synthetic SBP records spanning the
   macro's branch (below 140 vs at/above 140), reproducing exactly the array
   bookkeeping (ssbp[&time], intervenedk[&time], totinterv) the macro performs
   inside the simulation loop, with %let time = 1 standing in for the engine's
   per-iteration macro variable. The macro body itself is untouched from upstream. */

%let time = 1;

%macro bp_drop(percent = );
if sbp < 140 then do;
new_sbp = sbp;
end;
   if sbp >= 140 then do;
          new_sbp = sbp - (%sysevalf(&percent)/100)*sbp;
          sbp = new_sbp;
          sbp_totinterv = sbp_totinterv +1;
              intervened = 1;
              intervenedk[&time] =1;
              totinterv = totinterv+1;
  end;
  ssbp[&time] = new_sbp;
%mend;

data bp_drop_demo;
  array ssbp[4] ssbp1-ssbp4;
  array intervenedk[4] intervenedk1-intervenedk4;
  input id sbp;
  sbp_totinterv = 0;
  intervened = 0;
  totinterv = 0;
  %bp_drop(percent = 10);
  datalines;
1 132
2 148
3 118
4 156
5 141
6 127
7 165
8 138
;
run;

proc print data = bp_drop_demo noobs;
  var id sbp new_sbp intervened sbp_totinterv;
run;

proc means data = bp_drop_demo n mean min max;
  var new_sbp;
  class intervened;
run;
