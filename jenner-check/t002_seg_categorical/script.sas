/* Adapted from "Ana _Clara_Project.sas" (anaclarat/SAS_Middle_Project).
 * The original defines %CATEGORICAL(DATA,VAR) -- a univariate categorical
 * profiler (PROC FREQ NLEVELS + a PROC SGPLOT VBAR) -- and calls it as
 * %CATEGORICAL(SEG,DealerType); against the project's segmented customer
 * table. This bundle keeps the macro body unchanged and supplies a small
 * inline WORK.SEG standing in for the author's SEG dataset (built upstream
 * in the original from a PROC SQL join over the CRM extract), then invokes
 * the same macro call the author used. The loader's INPUT statement uses
 * colon-modified informats (Acctno: $14. DealerType: $2. ...), matching
 * the author's own style in the source script's CRM load. */

%MACRO CATEGORICAL(DATA,VAR);
 TITLE "UNIVARIATE ANALYSIS OF &VAR FOR &DATA";
  PROC FREQ DATA=&DATA NLEVELS;
  TABLE &VAR/MISSING;
 RUN;

TITLE "BARCHART OF &VAR FOR &DATA";
PROC SGPLOT DATA = &DATA;
 VBAR &VAR / FILLATTRS=(COLOR = Plum)DATASKIN=pressed;
 	STYLEATTRS
	BACKCOLOR=snow
    WALLCOLOR=WhiteSmoke
	AXISEXTENT= DATA
     ;
 RUN;
%MEND CATEGORICAL;

DATA SEG;
INPUT Acctno: $14. DealerType: $2. GoodCredit RatePlan;
DATALINES;
A0000000001    A1 1 1
A0000000002    A2 0 2
A0000000003    B1 1 1
A0000000004    A1 1 3
A0000000005    B2 0 2
A0000000006    A2 1 1
A0000000007    A1 1 2
A0000000008    B1 0 3
A0000000009    A2 1 1
A0000000010    B2 1 2
A0000000011    A1 0 1
A0000000012    A2 1 3
A0000000013    B1 1 1
A0000000014    A1 0 2
A0000000015    B2 1 2
;
RUN;

%CATEGORICAL(SEG,DealerType);
