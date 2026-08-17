/* Adapted from "Ana _Clara_Project.sas" (anaclarat/SAS_Middle_Project).
 * The original defines %NUMERICAL(DATA,VAR) -- a univariate continuous
 * profiler that runs PROC MEANS (N/NMISS/MEAN/MEDIAN/MODE/MIN/MAX/STDDEV/
 * VAR/RANGE/QRANGE) followed by a histogram + boxplot via PROC SGPLOT --
 * and calls it as %NUMERICAL(SEG,Sales); against the project's segmented
 * customer table. The macro body is unchanged; this bundle supplies a
 * small inline WORK.SEG with a Sales column standing in for the author's
 * segmented CRM extract, then makes the same macro call the author used. */

%MACRO NUMERICAL(DATA,VAR);
TITLE "THIS IS UNIVARIATE ANALYSIS FOR &VAR IN $DATA";
PROC MEANS DATA=&DATA N NMISS MEAN MEDIAN MODE MIN MAX STDDEV VAR RANGE QRANGE MAXDEC=2;
VAR &var;

 TITLE "THIS IS HISTOGRAM FOR &VAR";
 PROC SGPLOT DATA=&DATA;
  HISTOGRAM &VAR / fillattrs=(color = Plum)dataskin=pressed;
  DENSITY &VAR/ lineattrs= (color = black);
  DENSITY &VAR/type=kernel lineattrs= (color= darkBlue) ;
    STYLEATTRS
    BACKCOLOR=snow
    WALLCOLOR= WhiteSmoke;
  KEYLEGEND / LOCATION=inside POSITION=topright;
 RUN;
 QUIT;
 TITLE "THIS IS HORIZONTAL BOXPLOT FOR &VAR";
 PROC SGPLOT DATA=&DATA;
  HBOX &VAR / fillattrs=(color = Plum) dataskin=matte MEANATTRS=(symbol=DiamondFilled color=Turquoise);
    STYLEATTRS
    BACKCOLOR=snow
    WALLCOLOR=WhiteSmoke
	AXISEXTENT=DATA;
 RUN;
TITLE;
RUN;
%MEND NUMERICAL ;

DATA SEG;
INPUT Acctno $14. Sales;
DATALINES;
A0000000001    125
A0000000002     89
A0000000003    340
A0000000004    451
A0000000005     60
A0000000006    780
A0000000007    210
A0000000008     96
A0000000009    530
A0000000010    175
A0000000011     88
A0000000012    621
A0000000013    150
A0000000014    310
A0000000015     72
;
RUN;

%NUMERICAL(SEG,Sales);
