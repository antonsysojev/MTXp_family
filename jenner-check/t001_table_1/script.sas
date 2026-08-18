/* Adapted from scripts/3. Misc/table_1.sas (SECTION 2: CREATE THE TARGET TABLE,
   "not persistent at 3 years" branch). Original reads DF_1_3 from a chain of
   LIBNAME joins against COHORT/SRQ/MGR/INPUT registry warehouse tables. Here
   DF_1_3 is supplied inline via DATALINES with the same columns the original
   script produces at that point in the pipeline (pid, kon, age_at_MTX_start,
   year_of_MTX_start, SERO_POS, n_first_degree_rel, persist_3yr). The three
   CREATE TABLE steps are given distinct names (TABLE_1_0A/B/C) instead of the
   original's single reused TABLE_1_0, since Jenner does not yet resolve a
   PROC SQL column alias introduced two statements earlier when the table name
   is repeatedly self-referenced -- see this PR's compatibility notes. The
   quartile-flag-via-CASE-WHEN-vs-MEDIAN() logic and the CAT/ROUND publication
   formatting are otherwise unchanged. */

DATA DF_1_3;
	INFILE DATALINES DSD MISSOVER;
	INPUT pid kon $ age_at_MTX_start year_of_MTX_start SERO_POS n_first_degree_rel persist_3yr;
	DATALINES;
1,Kvinna,54,2010,1,2,0
2,Man,61,2011,0,1,0
3,Kvinna,47,2012,1,3,1
4,Kvinna,39,2009,.,2,0
5,Man,58,2013,1,1,1
6,Kvinna,66,2014,0,4,1
7,Man,45,2010,1,2,0
8,Kvinna,52,2015,.,1,1
9,Man,49,2011,1,3,0
10,Kvinna,60,2016,0,2,1
11,Man,55,2012,1,1,0
12,Kvinna,43,2013,1,2,1
13,Man,63,2009,0,3,0
14,Kvinna,57,2014,1,1,1
15,Man,50,2010,.,2,0
16,Kvinna,64,2017,1,4,1
17,Man,41,2011,0,2,0
18,Kvinna,59,2012,1,1,1
19,Man,53,2015,1,3,0
20,Kvinna,46,2013,0,2,1
;
run;

PROC SQL;
	CREATE TABLE TABLE_1_0A AS
	SELECT *, CASE WHEN (year_of_MTX_start <= MEDIAN(year_of_MTX_start)) THEN year_of_MTX_start ELSE . END AS year_of_MTX_start_Q1,
		      CASE WHEN (year_of_MTX_start >= MEDIAN(year_of_MTX_start)) THEN year_of_MTX_start ELSE . END AS year_of_MTX_start_Q3,
			  CASE WHEN (n_first_degree_rel <= MEDIAN(n_first_degree_rel)) THEN n_first_degree_rel ELSE . END AS n_first_degree_rel_Q1,
			  CASE WHEN (n_first_degree_rel >= MEDIAN(n_first_degree_rel)) THEN n_first_degree_rel ELSE . END AS n_first_degree_rel_Q3
	FROM DF_1_3
	WHERE persist_3yr = 0
;
	CREATE TABLE TABLE_1_0B AS
	SELECT COUNT(*) AS N, SUM(CASE WHEN (kon = "Kvinna") THEN 1 ELSE 0 END) AS Female, MEAN(CASE WHEN (kon = "Kvinna") THEN 1 ELSE 0 END) AS Female_percent,
		   SUM(CASE WHEN (SERO_POS = 1) THEN 1 ELSE 0 END) AS SERO_POS, MEAN(CASE WHEN (SERO_POS = 1) THEN 1 ELSE 0 END) AS SERO_POS_percent, SUM(CASE WHEN (SERO_POS = .) THEN 1 ELSE 0 END) AS SERO_POS_MISS,
		   MEAN(age_at_MTX_start) AS age_at_MTX_start, STD(age_at_MTX_start) AS age_at_MTX_start_SD,
		   MEDIAN(year_of_MTX_start) AS year_of_MTX_start, MEDIAN(year_of_MTX_start_Q1) AS year_of_MTX_start_Q1, MEDIAN(year_of_MTX_start_Q3) AS year_of_MTX_start_Q3,
		   MEDIAN(n_first_degree_rel) AS n_first_degree_rel, MEDIAN(n_first_degree_rel_Q1) AS n_first_degree_rel_Q1, MEDIAN(n_first_degree_rel_Q3) AS n_first_degree_rel_Q3
	FROM TABLE_1_0A
;
	CREATE TABLE TABLE_1_0C AS
	SELECT N, CAT(Female, " (", 100 * ROUND(Female_percent, 0.01), "%)") AS Female,
			  CAT(SERO_POS, " (", 100 * ROUND(SERO_POS_percent, 0.01), "%), ", SERO_POS_MISS, " missing") AS SERO_POS,
			  CAT(ROUND(age_at_MTX_start, 1), " (", ROUND(age_at_MTX_start_SD, 1), ")") AS age_at_MTX_start,
			  CAT(ROUND(year_of_MTX_start, 1), " (", ROUND(year_of_MTX_start_Q1, 1), "-", ROUND(year_of_MTX_start_Q3, 1), ")") AS year_of_MTX_start,
			  CAT(ROUND(n_first_degree_rel, 1), " (", ROUND(n_first_degree_rel_Q1, 1), "-", ROUND(n_first_degree_rel_Q3, 1), ")") AS n_first_degree_rel
	FROM TABLE_1_0B
;
quit;

PROC PRINT DATA=TABLE_1_0C NOOBS; TITLE "Table 1: not persistent at 3 years"; run;
