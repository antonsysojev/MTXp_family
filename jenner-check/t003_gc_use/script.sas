/* Adapted from scripts/3. Misc/gc_use.sas.
   Original reads INPUT.COHORT and SRQ.SRQ_TERAPI via LIBNAMEs pointing at a
   Swedish rheumatology registry warehouse (RASPA). Here COHORT and SRQ_TERAPI
   are supplied inline via DATALINES with the same columns. Logic is unchanged:
   find each patient's baseline (first-MTX-date) prescriptions, flag glucocorticoid
   ("cortisone") use at baseline, then break down gc_at_baseline stratified BY
   1-year persistence with PROC FREQ -- as in the original's first BY block. */

DATA COHORT;
	INFILE DATALINES DSD MISSOVER;
	INPUT pid p1yr p3yr;
	DATALINES;
1,0,0
2,1,1
3,0,1
4,1,1
5,0,0
6,0,1
7,1,1
8,0,0
9,1,1
10,0,0
;
run;

DATA SRQ_TERAPI;
	LENGTH preparat_kod $8 prep_typ $16;
	INFILE DATALINES DSD MISSOVER;
	INPUT pid order_date :yymmdd10. preparat_kod $ prep_typ $;
	FORMAT order_date yymmdd10.;
	DATALINES;
1,2010-01-04,MTX,csdmard
1,2010-01-04,GC,cortisone
2,2011-03-11,MTX,csdmard
3,2012-02-20,MTX,csdmard
3,2012-02-20,GC,cortisone
4,2009-11-02,MTX,csdmard
5,2013-06-15,MTX,csdmard
6,2014-01-09,MTX,csdmard
6,2014-01-09,GC,cortisone
7,2010-08-23,MTX,csdmard
8,2015-04-30,MTX,csdmard
9,2011-12-01,MTX,csdmard
9,2011-12-01,GC,cortisone
10,2016-07-19,MTX,csdmard
;
run;

PROC SQL;
	CREATE TABLE DF_1 AS
	SELECT pid, order_date AS MTX_order_date
	FROM SRQ_TERAPI
	WHERE preparat_kod = "MTX"
;
	CREATE TABLE DF_1_MIN AS
	SELECT pid, MIN(MTX_order_date) AS first_MTX_date FORMAT yymmdd10.
	FROM DF_1
	GROUP BY pid
;
	CREATE TABLE DF_1_JOINED AS
	SELECT DISTINCT a.pid, b.first_MTX_date, a.p1yr, a.p3yr
	FROM COHORT AS a
	INNER JOIN DF_1_MIN AS b
	ON a.pid = b.pid
;
quit;

PROC SQL;
	CREATE TABLE DF_2 AS
	SELECT a.*, b.prep_typ
	FROM DF_1_JOINED AS a
	INNER JOIN SRQ_TERAPI AS b
	ON a.pid = b.pid
	WHERE a.first_MTX_date = b.order_date
;
quit;

PROC SQL;
	CREATE TABLE DF_3_GC AS
	SELECT *, CASE WHEN prep_typ = "cortisone" THEN 1 ELSE 0 END AS gc
	FROM DF_2
;
	CREATE TABLE DF_3_SUM AS
	SELECT DISTINCT pid, p1yr, p3yr, SUM(gc) AS n_gc_at_baseline
	FROM DF_3_GC
	GROUP BY pid
;
	CREATE TABLE DF_3 AS
	SELECT pid, p1yr, p3yr, CASE WHEN n_gc_at_baseline > 0 THEN 1 ELSE 0 END AS gc_at_baseline
	FROM DF_3_SUM
	GROUP BY pid
	ORDER BY p1yr
;
quit;

PROC FREQ DATA = DF_3; TABLE gc_at_baseline; BY p1yr; run;
