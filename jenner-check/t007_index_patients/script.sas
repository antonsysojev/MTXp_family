/* Adapted from scripts/1. Data Extraction/index_patients.sas (STEP 0-1).
   Original reads INPUT.COHORT and SRQ.SRQ_TERAPI via LIBNAMEs pointing at a
   Swedish rheumatology registry warehouse (RASPA/SRQ). Here COHORT (pid/pid_rel
   pairs with 1yr persistence flags for both members) and SRQ_TERAPI (MTX order
   dates) are supplied inline via DATALINES. Logic is unchanged: find each
   member's first MTX date via GROUP BY/HAVING MIN, then (STEP 1) keep only
   pairs where the index patient (pid) started MTX at least a year AFTER their
   relative (pid_rel) did, aggregating to the binary "any relative persistent
   at 1yr" exposure -- the exploratory family-history analysis variable. */

DATA COHORT;
	INFILE DATALINES DSD MISSOVER;
	INPUT pid pid_rel p1yr kon $ age_at_MTX_start dis_deb_year;
	DATALINES;
1,2,1,Kvinna,45,2009
1,3,1,Kvinna,45,2009
4,5,0,Man,52,2011
6,7,1,Kvinna,38,2013
8,9,0,Man,60,2008
;
run;

DATA SRQ_TERAPI;
	LENGTH preparat_kod $8;
	INFILE DATALINES DSD MISSOVER;
	INPUT pid order_date :yymmdd10. preparat_kod $;
	FORMAT order_date yymmdd10.;
	DATALINES;
1,2011-01-15,MTX
2,2009-01-10,MTX
3,2010-06-01,MTX
4,2012-03-20,MTX
5,2011-11-02,MTX
6,2015-08-14,MTX
7,2010-02-01,MTX
8,2009-09-09,MTX
9,2009-05-05,MTX
;
run;

* --- STEP 0 --- IDENTIFY THE MTX START DATES --;
PROC SQL;
	CREATE TABLE INDEX_0A AS
	SELECT a.*, b.order_date AS ind_first_MTX
	FROM COHORT AS a
	LEFT JOIN SRQ_TERAPI AS b
	ON a.pid = b.pid
	WHERE preparat_kod = "MTX"
;
	CREATE TABLE INDEX_0B AS
	SELECT *
	FROM INDEX_0A
	GROUP BY pid
	HAVING ind_first_MTX = min(ind_first_MTX)
;
	CREATE TABLE INDEX_0C AS
	SELECT a.*, b.order_date AS rel_first_MTX
	FROM INDEX_0B AS a
	LEFT JOIN SRQ_TERAPI AS b
	ON a.pid_rel = b.pid
	WHERE preparat_kod = "MTX"
;
	CREATE TABLE INDEX_0 AS
	SELECT *
	FROM INDEX_0C
	GROUP BY pid_rel
	HAVING rel_first_MTX = min(rel_first_MTX)
	ORDER BY pid, pid_rel
;
quit;

* --- STEP 1 --- IDENTIFY ALL INDIVIDUALS WITH A RELATIVE STARTING TREATMENT AT LEAST ONE YEAR PRIOR --;
PROC SQL;
	CREATE TABLE INDEX_1A AS
	SELECT *
	FROM INDEX_0
	WHERE ind_first_MTX > rel_first_MTX + 365
;
	CREATE TABLE INDEX_1 AS
	SELECT DISTINCT pid, p1yr,
		   kon, age_at_MTX_start, dis_deb_year
	FROM INDEX_1A
	GROUP BY pid
;
quit;

PROC PRINT DATA=INDEX_1 NOOBS; run;
