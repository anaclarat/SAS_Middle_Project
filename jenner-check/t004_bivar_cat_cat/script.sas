/* Adapted from "Ana _Clara_Project.sas" (anaclarat/SAS_Middle_Project).
 * The original defines %BIVAR_CAT_CAT(DATA,VAR1,VAR2) -- a categorical vs
 * categorical association test (PROC SORT + PROC FREQ crosstab with
 * CHISQ) -- and calls it repeatedly, e.g. %BIVAR_CAT_CAT(SEG,ACTIVE,
 * GOODCREDIT); to test whether account status is associated with credit
 * standing. The macro body, including its null-hypothesis TITLE2 and
 * chi-square-assumptions FOOTNOTE, is unchanged; this bundle supplies a
 * small inline WORK.SEG with Active/GoodCredit columns standing in for
 * the author's segmented CRM extract, then makes the same call. */

%MACRO BIVAR_CAT_CAT(DATA,VAR1,VAR2);
TITLE "BIVARIATE ANALYSIS OF &VAR1 AND &VAR2 FOR &DATA";
TITLE2 "Null hypothesis:  &VAR1 is independent of the &VAR2";
FOOTNOTE "If condition of chi-square are satisfied and p-value is less than significant level (5%),reject null hypothesis:
There is a relationship between them at 5% significant level.";
PROC SORT DATA=&DATA;
BY &VAR1 &VAR2;
PROC FREQ DATA = &DATA /*ORDER = FREQ*/;
TABLES &VAR1*&VAR2/ MISSING PLOTS = FREQPLOT CHISQ;
RUN;
TITLE;
TITLE2;
FOOTNOTE1;
%MEND BIVAR_CAT_CAT;

DATA SEG;
INPUT Active $1. GoodCredit;
DATALINES;
Y 1
Y 1
Y 0
N 1
Y 1
N 0
Y 1
N 1
Y 0
Y 1
N 1
Y 1
Y 0
N 0
Y 1
Y 1
N 1
Y 0
Y 1
N 1
;
RUN;

%BIVAR_CAT_CAT(SEG,ACTIVE,GOODCREDIT);
