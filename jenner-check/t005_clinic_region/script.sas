/* Adapted from scripts/3. Misc/clinic_region.sas.
   Original reads IN.COHORT and SRQ.SRQ_BASDATA via LIBNAMEs pointing at a
   Swedish registry warehouse (RASPA/SRQ). Here COHORT (pid/pid_rel pairs with
   1yr/3yr persistence flags for both members) and SRQ_BASDATA (clinic/county/
   region per pid) are supplied inline via DATALINES. Logic is unchanged: join
   SRQ_BASDATA onto the pair twice (once per member) to compare clinic ("tillhor"),
   county ("lan") and region concordance, then -- as in the original -- flag pairs
   concordant for 1-year persistence AND for clinic. */

DATA COHORT;
	INFILE DATALINES DSD MISSOVER;
	INPUT pid pid_rel persist_1yr rel_persist_1yr persist_3yr rel_persist_3yr;
	DATALINES;
1,2,1,1,0,1
3,4,0,1,1,1
5,6,1,0,0,0
7,8,0,0,1,0
9,10,1,1,1,1
;
run;

DATA SRQ_BASDATA;
	LENGTH tillhor $16 lan $16 region $16;
	INFILE DATALINES DSD MISSOVER;
	INPUT pid tillhor $ lan $ region $;
	DATALINES;
1,Karolinska,Stockholm,Ost
2,Karolinska,Stockholm,Ost
3,Skane,Skane,Syd
4,Lund,Skane,Syd
5,Sahlgrenska,VGR,Vast
6,Sahlgrenska,VGR,Vast
7,Umea,Vasterbotten,Norr
8,Umea,Vasterbotten,Norr
9,Uppsala,Uppsala,Ost
10,Orebro,Orebro,Ost
;
run;

* -- APPEND ON THE CLINIC AND REGION --;
PROC SQL;
	CREATE TABLE CL_REG_1 AS
	SELECT a.pid, a.pid_rel, a.persist_1yr, a.rel_persist_1yr, a.persist_3yr, a.rel_persist_3yr,
		   b.tillhor, b.lan, b.region
	FROM COHORT AS a
	LEFT JOIN SRQ_BASDATA AS b
	ON a.pid = b.pid
;
quit;

PROC SQL;
	CREATE TABLE CL_REG_2 AS
	SELECT a.*, b.tillhor AS tillhor_rel, b.lan AS lan_rel, b.region AS region_rel
	FROM CL_REG_1 AS a
	LEFT JOIN SRQ_BASDATA AS b
	ON a.pid_rel = b.pid
;
quit;

* -- MARGINAL CONCORDANCE --;
PROC SQL;
	CREATE TABLE CL_REG_3 AS
	SELECT CASE WHEN (tillhor = tillhor_rel) THEN 1 ELSE 0 END AS tillhor_CONC,
		   CASE WHEN (lan = lan_rel) THEN 1 ELSE 0 END AS lan_CONC,
		   CASE WHEN (region = region_rel) THEN 1 ELSE 0 END AS region_CONC, *
	FROM CL_REG_2
;
quit;

* -- CONCORDANCE AMONG PAIRS CONCORDANT FOR PERSISTENCE (ONE YEAR) --;
PROC SQL;
	CREATE TABLE CL_REG_4 AS
	SELECT CASE WHEN (persist_1yr = rel_persist_1yr) THEN 1 ELSE 0 END AS p1yr_CONC, *
	FROM CL_REG_3
;
quit;

PROC SQL;
	CREATE TABLE TILLHOR_CONC_P1YR AS
	SELECT *
	FROM CL_REG_4
	WHERE tillhor_CONC = 1 AND p1yr_CONC = 1
;
quit;

PROC PRINT DATA=TILLHOR_CONC_P1YR NOOBS; run;
