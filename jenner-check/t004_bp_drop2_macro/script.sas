/* Caller for the %bp_drop2 macro defined verbatim in 01_sas_macro/stroke.sas
   (lines 48-85). This is the tiered "5% if 120-130, 10% if 130-140, 15% if
   140-150, 20% if >150" SBP-reduction intervention used by %let interv5 in
   stroke.sas -- invoked by the external %gformula() engine via
   intusermacro1 = bp_drop2(percent = 5).

   As with %bp_drop (t003), %gformula isn't available to run standalone, so
   this bundle drives %bp_drop2 directly against synthetic SBP records that
   cross every one of its five branches, to exercise the actual tiered
   reduction logic exactly as authored upstream. &time stands in for the
   macro variable the %gformula() engine sets per simulated timepoint
   (stroke.sas's own time = years argument), used here as the array
   subscript into ssbp[]/intervenedk[]. */

%let time = 1;

%macro bp_drop2(percent = );
if sbp le 120 then do;
new_sbp = sbp;
end;
else if sbp > 120 and sbp le 130 then do;
         new_sbp = sbp - (%sysevalf(&percent)/100)*sbp;
         sbp = new_sbp;
         sbp_totinterv = sbp_totinterv +1;
              intervened = 1;
              intervenedk[&time] =1;
              totinterv = totinterv+1;
			  end;
else if sbp > 130 and sbp le 140 then do;
         new_sbp = sbp - (%sysevalf(&percent + 5)/100)*sbp;
         sbp = new_sbp;
         sbp_totinterv = sbp_totinterv +1;
              intervened = 1;
              intervenedk[&time] =1;
              totinterv = totinterv+1;
			  end;
else if sbp > 140 and sbp le 150 then do;
          new_sbp = sbp - (%sysevalf(&percent + 10)/100)*sbp;
          sbp = new_sbp;
          sbp_totinterv = sbp_totinterv +1;
              intervened = 1;
              intervenedk[&time] =1;
              totinterv = totinterv+1;
			  end;
else if sbp > 150 then do;
 		  new_sbp = sbp -(%sysevalf(&percent + 15)/100)*sbp;
          sbp = new_sbp;
          sbp_totinterv = sbp_totinterv +1;
              intervened = 1;
              intervenedk[&time] =1;
              totinterv = totinterv+1;
  end;
  ssbp[&time] = new_sbp;
%mend;

data bp_drop2_demo;
  array ssbp[4] ssbp1-ssbp4;
  array intervenedk[4] intervenedk1-intervenedk4;
  input id sbp;
  sbp_totinterv = 0;
  intervened = 0;
  totinterv = 0;
  %bp_drop2(percent = 5);
  datalines;
1 115
2 125
3 135
4 145
5 158
6 120
7 130
8 150
;
run;

proc print data = bp_drop2_demo noobs;
  var id sbp new_sbp intervened sbp_totinterv;
run;

proc means data = bp_drop2_demo n mean min max;
  var new_sbp;
  class intervened;
run;
