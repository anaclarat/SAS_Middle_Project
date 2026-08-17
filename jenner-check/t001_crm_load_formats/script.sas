/* Adapted from "Ana _Clara_Project.sas" (anaclarat/SAS_Middle_Project).
 * Original reads PERM.CRM via LIBNAME PERM "D:\...\Data" and
 * INFILE "D:\...\New_Wireless_Fixed.txt" (a Windows path that only exists
 * on the author's machine). This bundle keeps the PROC FORMAT block and the
 * column-pointer INPUT statement byte-for-byte, and swaps the external
 * INFILE for an inline DATALINES block laid out on the same fixed columns
 * (@1 Acctno .. @85 Sales) so the load, formats, and PROC CONTENTS/PRINT
 * run unmodified against sample data shaped like the author's telecom CRM
 * extract. */

/*FORMATS*/
PROC FORMAT;
	VALUE G_CREDIT_F
		0 = "N"
		1 = "Y"
	OTHER = "Missing"
		;

	VALUE SALES_F
		  0 -< 100 = "< $100"
		100 -< 500 = "$100 - $500"
		500 -< 800 = "$500 - $800"
		800 - HIGH = "> $800"
			. = "Missing"
		;

	VALUE AGE_F
		LOW - 20 = " <20 years"
		 21 - 40 = "21 - 40 years"
		 41 - 60 = "41 - 60 years"
		 60 - HIGH = "> 60 years"
		 	OTHER  = "Missing"
		 ;

	VALUE TENURE_F
		LOW - 30  = "30 days"
		 31 - 60  = "31 - 60 days"
		 61 - 365 = "61 - 365 days"
		366 - HIGH = "> 1 year"
			OTHER  = "Missing"
		 ;
RUN;

/*Data Input*/
DATA WORK.CRM;
INFILE DATALINES DSD DLM = " "  ;
INPUT @1 Acctno: $14. @15 Actdt:mmddyy10. @26 Deactdt: mmddyy10. @41 DeactReason: $4. @53 GoodCredit: 1. @62 RatePlan: 1.
@65 DealerType: $2. @74 Age  @80 Province: $2. @85 Sales dollar6.2;*$8.;
FORMAT Actdt mmddyy10. Deactdt: mmddyy10. Sales dollar8.2 GoodCredit $g_credit_f.;
LABEL
Acctno = "A/c Number"
Actdt = "A/c Activation Date"
Deactdt = "A/c Deactivation Date"
DeactReason = "Deactivation Reason"
GoodCredit = "Good Credit?"
RatePlan = "Rate plan"
DealerType = "Dealer Type"
Age = "Age"
Province = "Province"
Sales = "Sales Amount";
DATALINES;
A0000000001   01/15/1999 03/22/2000     NEED        1        1  A1       34    ON   125.50
A0000000002   02/10/1999                            0        2  A2       45    QC   89.25
A0000000003   03/05/1999 12/01/2000     COST        1        1  B1       22    BC   340.00
A0000000004   04/20/1999                            1        3  A1       60    ON   450.75
A0000000005   05/11/1999 07/07/2000     NEED        0        2  B2       29    AB   60.10
A0000000006   06/02/1999                            1        1  A2       51    QC   780.00
A0000000007   07/19/1999 09/09/2000     SVC         1        2  A1       38    ON   210.40
A0000000008   08/23/1999                            0        3  B1       19    BC   95.60
A0000000009   09/14/1999 11/30/2000     NEED        1        1  A2       63    ON   530.00
A0000000010   10/08/1999                            1        2  B2       41    QC   175.25
A0000000011   11/02/1999 01/15/2001     COST        0        1  A1       27    AB   88.00
A0000000012   12/25/1999                            1        3  A2       55    ON   620.90
A0000000013   01/03/2000 02/14/2001     SVC         1        1  B1       33    BC   150.00
A0000000014   02/17/2000                            0        2  A1       48    QC   310.15
A0000000015   03/29/2000 04/18/2001     NEED        1        2  B2       24    ON   72.30
;
RUN;

PROC CONTENTS DATA=WORK.CRM; RUN;

TITLE " ";
TITLE2 "FIRST VIEW OF DATA SET";
TITLE3 " ";
TITLE4 "SAMPLE OBSERVATIONS";
PROC PRINT DATA = WORK.CRM (OBS = 5);RUN;
TITLE1;
TITLE2;
TITLE3;
TITLE4;
