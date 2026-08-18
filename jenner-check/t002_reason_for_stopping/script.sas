/* Adapted from scripts/3. Misc/reason_for_stopping.sas.
   Original reads INPUT.COHORT and SRQ.SRQ_TERAPI via LIBNAMEs pointing at a
   Swedish rheumatology registry warehouse (RASPA). Here COHORT and SRQ_TERAPI
   are supplied inline via DATALINES with the same columns/logic: patients not
   persistent at 1 year (p1yr = 0) are joined against their MTX therapy record
   to look up "orsak" (reason for stopping), then tallied with PROC FREQ --
   exactly as the original two-part pipeline does for the 1-year cohort. */

DATA COHORT;
	INFILE DATALINES DSD MISSOVER;
	INPUT pid p1yr;
	DATALINES;
1,0
2,1
3,0
4,1
5,0
6,0
7,1
8,0
9,1
10,0
;
run;

DATA SRQ_TERAPI;
	LENGTH preparat_kod $8 orsak $32;
	INFILE DATALINES DSD MISSOVER;
	INPUT pid preparat_kod $ orsak $;
	DATALINES;
1,MTX,Biverkning
2,MTX,God_effekt
3,MTX,Utebliven_effekt
4,MTX,God_effekt
5,MTX,Biverkning
6,MTX,Utebliven_effekt
7,MTX,God_effekt
8,MTX,Annat
9,MTX,God_effekt
10,MTX,Biverkning
;
run;

PROC SQL;
	CREATE TABLE NOT_PERSISTENT_1YR AS
	SELECT DISTINCT pid
	FROM COHORT
	WHERE p1yr = 0
;
quit;

PROC SQL;
	CREATE TABLE REASON_FOR_STOPPING_1YR AS
	SELECT a.*, b.preparat_kod, b.orsak
	FROM NOT_PERSISTENT_1YR AS a
	LEFT JOIN SRQ_TERAPI AS b
	ON a.pid = b.pid
	WHERE preparat_kod = "MTX"
;
quit;

PROC FREQ DATA = REASON_FOR_STOPPING_1YR; TABLE orsak; run;
