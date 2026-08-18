/* Adapted from scripts/1. Data Extraction/main_extraction.sas (STEP 1-4).
   Original reads SRQ.SRQ_basdata via a LIBNAME pointing at a Swedish
   rheumatology registry warehouse (RASPA/SRQ) and writes each step to
   OUT.SRQ_n. Here SRQ_basdata is supplied inline via DATALINES with the same
   columns, and each step's output keeps its own name (SRQ_1..SRQ_4) exactly
   as the original's sequential filtering pipeline: (1) drop duplicated pid,
   (2) keep only RA-coded patients, (3) keep inclusions from 1999-2019,
   (4) keep only "early RA" (tidig_ra = 1). */

DATA SRQ_basdata;
	LENGTH diagnosgrupp1 $8 diagnosgrupp2 $8;
	INFILE DATALINES DSD MISSOVER;
	INPUT pid diagnosgrupp1 $ diagnosgrupp2 $ inclusion_date :yymmdd10. tidig_ra;
	FORMAT inclusion_date yymmdd10.;
	DATALINES;
1,RA,,2005-03-01,1
1,RA,,2005-03-01,1
2,RA,,2010-06-15,1
3,PSA,RA,2012-01-20,0
4,RA,,1997-05-11,1
5,RA,,2015-09-30,1
6,SLE,,2011-02-14,1
7,RA,,2020-11-05,1
8,RA,,2008-07-22,1
9,RA,,2013-04-18,1
10,RA,,2009-12-01,1
;
run;

* --- STEP 1 --- REMOVE DUPLICATED IDS --;
PROC SQL;
	CREATE TABLE SRQ_1 AS
	SELECT *, COUNT(pid) AS n_duplicates
	FROM SRQ_basdata
	GROUP BY pid
	HAVING n_duplicates = 1
;
quit;

* --- STEP 2 --- FILTER OUT NON-RA PATIENTS --;
PROC SQL;
	CREATE TABLE SRQ_2 AS
	SELECT *
	FROM SRQ_1
	WHERE diagnosgrupp1 = "RA" OR diagnosgrupp2 = "RA"
;
quit;

* --- STEP 3 --- FILTER OUT LATE AND EARLY SRQ INCLUSIONS --;
PROC SQL;
	CREATE TABLE SRQ_3 AS
	SELECT *
	FROM SRQ_2
	WHERE YEAR(inclusion_date) BETWEEN 1999 AND 2019
;
quit;

* --- STEP 4 --- FILTER OUT NON EARLY RA PATIENTS --;
PROC SQL;
	CREATE TABLE SRQ_4 AS
	SELECT *
	FROM SRQ_3
	WHERE tidig_ra = 1
;
quit;

PROC PRINT DATA=SRQ_4 NOOBS; run;
