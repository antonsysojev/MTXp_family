/* Adapted from scripts/3. Misc/fdrs_among_TRA.sas.
   Original reads IN.SRQ_5, MGR.SIBLINGS, MGR.CHILDREN, MGR.PARENTS via LIBNAMEs
   pointing at a Swedish registry warehouse (RASPA/MGR). Here those four tables
   are supplied inline via DATALINES. Logic is unchanged: build a long pedigree
   table (one row per pid/relative/relationship-type) via three OUTER UNION CORR
   blocks -- siblings, children, and parents -- then restrict to first-degree
   relatives (child/mother/father/full-sibling) where both pid and the relative
   are in the study cohort (SRQ_5). */

DATA SRQ_5;
	INPUT pid;
	DATALINES;
1
2
3
4
5
6
7
9
10
;
run;

DATA SIBLINGS;
	LENGTH syskontyp $16;
	INFILE DATALINES DSD MISSOVER;
	INPUT pid pid_sibling syskontyp $;
	DATALINES;
1,2,Helsyskon
3,4,Halvsyskon
5,6,Helsyskon
;
run;

DATA CHILDREN;
	INFILE DATALINES DSD MISSOVER;
	INPUT pid pid_child;
	DATALINES;
1,7
2,8
;
run;

DATA PARENTS;
	INFILE DATALINES DSD MISSOVER;
	INPUT pid pid_father pid_mother;
	DATALINES;
3,9,10
4,9,10
5,11,12
;
run;

PROC SQL;
	CREATE TABLE DF_1 AS
	(SELECT pid, pid_sibling AS pid_rel, syskontyp AS reltyp
	 FROM SIBLINGS
	 OUTER UNION CORR
	 SELECT pid, pid_child AS pid_rel, "Barn" as reltyp
	 FROM CHILDREN)
	 	OUTER UNION CORR
	(SELECT pid, pid_father AS pid_rel, "Father" as reltyp
	 FROM PARENTS
	 OUTER UNION CORR
	 SELECT pid, pid_mother AS pid_rel, "Mother" as reltyp
	 FROM PARENTS)
	ORDER BY pid
;
	CREATE TABLE DF_2 AS
	SELECT *
	FROM DF_1
	WHERE pid IN (SELECT pid
				  FROM SRQ_5)
;
	CREATE TABLE DF_3 AS
	SELECT *
	FROM DF_2
	WHERE pid_rel IN (SELECT pid
					  FROM SRQ_5) AND
		  NOT missing(pid_rel) AND
		  (reltyp = "Barn" OR reltyp = "Mother" OR reltyp = "Father" OR reltyp = "Helsyskon")
;
quit;

PROC PRINT DATA=DF_3 NOOBS; run;
