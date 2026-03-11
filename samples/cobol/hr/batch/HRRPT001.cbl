       IDENTIFICATION DIVISION.
       PROGRAM-ID. HRRPT001.
      ******************************************************************
      * HRRPT001 - EMPLOYEE ROSTER REPORT
      *
      * BATCH PROGRAM - Run via JCL
      *
      * FUNCTION: Reads the Employee Master VSAM file sequentially
      *           and produces a formatted employee roster report.
      *           Supports department filtering via parameter card.
      *           Produces control breaks by department.
      *
      * FILES:    EMPFILE  - Employee Master VSAM KSDS (Input)
      *           DPTFILE  - Department Master VSAM KSDS (Input)
      *           RPTFILE  - Report Output (QSAM, LRECL=133)
      *           PARMFILE - Parameter Card (QSAM, LRECL=80)
      *
      * DATE:     2024-01-15
      * AUTHOR:   HR SYSTEMS TEAM
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.

           SELECT EMPFILE
               ASSIGN TO EMPFILE
               ORGANIZATION IS INDEXED
               ACCESS MODE IS SEQUENTIAL
               RECORD KEY IS EMP-ID
               FILE STATUS IS WS-EMP-STATUS.

           SELECT DPTFILE
               ASSIGN TO DPTFILE
               ORGANIZATION IS INDEXED
               ACCESS MODE IS RANDOM
               RECORD KEY IS DEPT-CODE
               FILE STATUS IS WS-DPT-STATUS.

           SELECT RPTFILE
               ASSIGN TO RPTFILE
               ORGANIZATION IS SEQUENTIAL
               FILE STATUS IS WS-RPT-STATUS.

           SELECT PARMFILE
               ASSIGN TO PARMFILE
               ORGANIZATION IS SEQUENTIAL
               FILE STATUS IS WS-PARM-STATUS.

       DATA DIVISION.
       FILE SECTION.

       FD  EMPFILE.
           COPY EMPRECRD.

       FD  DPTFILE.
           COPY DEPTRECRD.

       FD  RPTFILE
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS
           RECORD CONTAINS 133 CHARACTERS.
       01  REPORT-LINE             PIC X(133).

       FD  PARMFILE
           RECORDING MODE IS F
           RECORD CONTAINS 80 CHARACTERS.
       01  PARM-RECORD             PIC X(80).

       WORKING-STORAGE SECTION.

       01  WS-FILE-STATUS.
           05  WS-EMP-STATUS       PIC X(02).
           05  WS-DPT-STATUS       PIC X(02).
           05  WS-RPT-STATUS       PIC X(02).
           05  WS-PARM-STATUS      PIC X(02).

       01  WS-FLAGS.
           05  WS-EOF-FLAG         PIC X(01) VALUE 'N'.
               88  END-OF-FILE     VALUE 'Y'.
               88  NOT-END-OF-FILE VALUE 'N'.
           05  WS-PARM-EOF-FLAG    PIC X(01) VALUE 'N'.
               88  PARM-EOF        VALUE 'Y'.
           05  WS-FILTER-FLAG      PIC X(01) VALUE 'N'.
               88  FILTER-BY-DEPT  VALUE 'Y'.
               88  NO-FILTER       VALUE 'N'.

       01  WS-PARM-DATA.
           05  WS-PARM-KEYWORD     PIC X(08).
           05  FILLER              PIC X(01).
           05  WS-PARM-VALUE       PIC X(71).

       01  WS-FILTER-DEPT          PIC X(04) VALUE SPACES.

       01  WS-COUNTERS.
           05  WS-PAGE-NUM         PIC 9(04) VALUE ZEROS.
           05  WS-LINE-COUNT       PIC 9(02) VALUE 99.
           05  WS-LINES-PER-PAGE   PIC 9(02) VALUE 55.
           05  WS-TOTAL-EMPS       PIC 9(06) VALUE ZEROS.
           05  WS-DEPT-EMPS        PIC 9(04) VALUE ZEROS.
           05  WS-ACTIVE-EMPS      PIC 9(06) VALUE ZEROS.
           05  WS-INACTIVE-EMPS    PIC 9(06) VALUE ZEROS.

       01  WS-DEPT-SAVE            PIC X(04) VALUE SPACES.
       01  WS-DEPT-NAME-SAVE       PIC X(30) VALUE SPACES.

       01  WS-DATE-FIELDS.
           05  WS-CURRENT-DATE.
               10  WS-CURR-YYYY   PIC 9(04).
               10  WS-CURR-MM     PIC 9(02).
               10  WS-CURR-DD     PIC 9(02).
           05  WS-DISPLAY-DATE     PIC X(10).

       01  WS-SALARY-TOTALS.
           05  WS-DEPT-SAL-TOTAL   PIC S9(11)V99 VALUE ZEROS.
           05  WS-GRAND-SAL-TOTAL  PIC S9(13)V99 VALUE ZEROS.

       01  WS-EDIT-FIELDS.
           05  WS-EDIT-SALARY      PIC $$$,$$$,$$9.99.
           05  WS-EDIT-SAL-TOTAL   PIC $$$,$$$,$$9.99.
           05  WS-EDIT-GRAND-TOT   PIC $$$$,$$$,$$9.99.

      * Report header line 1
       01  RPT-HEADER-1.
           05  FILLER              PIC X(01) VALUE '1'.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(40)
               VALUE 'ACME CORPORATION'.
           05  FILLER              PIC X(30) VALUE SPACES.
           05  FILLER              PIC X(07) VALUE 'DATE: '.
           05  RPT-H1-DATE         PIC X(10).
           05  FILLER              PIC X(10) VALUE SPACES.
           05  FILLER              PIC X(06) VALUE 'PAGE: '.
           05  RPT-H1-PAGE         PIC Z,ZZ9.
           05  FILLER              PIC X(19) VALUE SPACES.

      * Report header line 2
       01  RPT-HEADER-2.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(40)
               VALUE 'EMPLOYEE ROSTER REPORT - HRRPT001'.
           05  FILLER              PIC X(87) VALUE SPACES.

      * Report header line 3 (filter info)
       01  RPT-HEADER-3.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  RPT-H3-FILTER       PIC X(50).
           05  FILLER              PIC X(77) VALUE SPACES.

      * Column header line 1
       01  RPT-COL-HDR-1.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(06) VALUE 'EMP ID'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(25) VALUE 'EMPLOYEE NAME'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(04) VALUE 'DEPT'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(25) VALUE 'JOB TITLE'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(02) VALUE 'GR'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(10) VALUE 'HIRE DATE'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(06) VALUE 'STATUS'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(14) VALUE 'ANNUAL SALARY'.
           05  FILLER              PIC X(33) VALUE SPACES.

      * Column header underline
       01  RPT-COL-HDR-2.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(06) VALUE '------'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(25) VALUE
               '-------------------------'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(04) VALUE '----'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(25) VALUE
               '-------------------------'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(02) VALUE '--'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(10) VALUE '----------'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(06) VALUE '------'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(14) VALUE '--------------'.
           05  FILLER              PIC X(33) VALUE SPACES.

      * Detail line
       01  RPT-DETAIL-LINE.
           05  FILLER              PIC X(01) VALUE ' '.
           05  RPT-DT-EMPID        PIC X(06).
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-NAME         PIC X(25).
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-DEPT         PIC X(04).
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-TITLE        PIC X(25).
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-GRADE        PIC X(02).
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-HIRE         PIC X(10).
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-STATUS       PIC X(06).
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-SALARY       PIC $$$,$$$,$$9.99.
           05  FILLER              PIC X(19) VALUE SPACES.

      * Department subtotal line
       01  RPT-DEPT-TOTAL.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(10) VALUE SPACES.
           05  FILLER              PIC X(20)
               VALUE '*** DEPT TOTAL FOR: '.
           05  RPT-DPT-NAME        PIC X(30).
           05  FILLER              PIC X(10) VALUE SPACES.
           05  FILLER              PIC X(07) VALUE 'COUNT: '.
           05  RPT-DPT-COUNT       PIC Z,ZZ9.
           05  FILLER              PIC X(03) VALUE SPACES.
           05  FILLER              PIC X(08) VALUE 'SALARY: '.
           05  RPT-DPT-SAL-TOT     PIC $$$,$$$,$$9.99.
           05  FILLER              PIC X(15) VALUE SPACES.

      * Grand total line
       01  RPT-GRAND-TOTAL.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(10) VALUE '=========='.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(24)
               VALUE 'GRAND TOTAL EMPLOYEES: '.
           05  RPT-GT-TOTAL        PIC ZZ,ZZ9.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(08) VALUE 'ACTIVE: '.
           05  RPT-GT-ACTIVE       PIC ZZ,ZZ9.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(10) VALUE 'INACTIVE: '.
           05  RPT-GT-INACTIVE     PIC ZZ,ZZ9.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(16)
               VALUE 'TOTAL SALARIES: '.
           05  RPT-GT-SAL-TOT      PIC $$$$,$$$,$$9.99.
           05  FILLER              PIC X(04) VALUE SPACES.

       PROCEDURE DIVISION.
      ******************************************************************
      * MAIN LOGIC
      ******************************************************************
       0000-MAIN-LOGIC.

           PERFORM 1000-INITIALIZE
           PERFORM 2000-PROCESS-RECORDS
               UNTIL END-OF-FILE
           PERFORM 3000-FINALIZE
           STOP RUN
           .

      ******************************************************************
      * 1000 - INITIALIZE
      ******************************************************************
       1000-INITIALIZE.

           MOVE FUNCTION CURRENT-DATE(1:8) TO WS-CURRENT-DATE
           STRING WS-CURR-MM '/' WS-CURR-DD '/' WS-CURR-YYYY
               DELIMITED BY SIZE
               INTO WS-DISPLAY-DATE
           END-STRING

           OPEN INPUT  EMPFILE
                       DPTFILE
                       PARMFILE
                OUTPUT RPTFILE

           IF WS-EMP-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING EMPLOYEE FILE: ' WS-EMP-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF

           IF WS-RPT-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING REPORT FILE: ' WS-RPT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF

      * Read parameter card for department filter
           PERFORM 1100-READ-PARAMETERS
           .

      ******************************************************************
      * 1100 - READ PARAMETER FILE
      ******************************************************************
       1100-READ-PARAMETERS.

           READ PARMFILE INTO WS-PARM-DATA
               AT END
                   SET PARM-EOF TO TRUE
               NOT AT END
                   IF WS-PARM-KEYWORD = 'DEPT    '
                       MOVE WS-PARM-VALUE(1:4) TO WS-FILTER-DEPT
                       SET FILTER-BY-DEPT TO TRUE
                       DISPLAY 'FILTERING BY DEPARTMENT: '
                           WS-FILTER-DEPT
                   END-IF
           END-READ
           .

      ******************************************************************
      * 2000 - PROCESS EMPLOYEE RECORDS
      ******************************************************************
       2000-PROCESS-RECORDS.

           READ EMPFILE
               AT END
                   SET END-OF-FILE TO TRUE
               NOT AT END
                   PERFORM 2100-PROCESS-ONE-RECORD
           END-READ
           .

      ******************************************************************
      * 2100 - PROCESS ONE EMPLOYEE RECORD
      ******************************************************************
       2100-PROCESS-ONE-RECORD.

      * Apply department filter if specified
           IF FILTER-BY-DEPT
               IF EMP-DEPT-CODE NOT = WS-FILTER-DEPT
                   GO TO 2100-EXIT
               END-IF
           END-IF

      * Check for department break
           IF EMP-DEPT-CODE NOT = WS-DEPT-SAVE
               IF WS-DEPT-SAVE NOT = SPACES
                   PERFORM 2200-DEPT-BREAK
               END-IF
               MOVE EMP-DEPT-CODE TO WS-DEPT-SAVE
               PERFORM 2300-GET-DEPT-NAME
           END-IF

      * Count employees
           ADD 1 TO WS-TOTAL-EMPS
           ADD 1 TO WS-DEPT-EMPS

           IF EMP-ACTIVE
               ADD 1 TO WS-ACTIVE-EMPS
           ELSE
               ADD 1 TO WS-INACTIVE-EMPS
           END-IF

      * Accumulate salary totals
           ADD EMP-ANNUAL-SALARY TO WS-DEPT-SAL-TOTAL
           ADD EMP-ANNUAL-SALARY TO WS-GRAND-SAL-TOTAL

      * Check for page break
           IF WS-LINE-COUNT >= WS-LINES-PER-PAGE
               PERFORM 8000-PRINT-HEADERS
           END-IF

      * Format detail line
           INITIALIZE RPT-DETAIL-LINE
           MOVE EMP-ID             TO RPT-DT-EMPID

           STRING EMP-LAST-NAME DELIMITED BY SPACES
                  ', '           DELIMITED BY SIZE
                  EMP-FIRST-NAME DELIMITED BY SPACES
               INTO RPT-DT-NAME
           END-STRING

           MOVE EMP-DEPT-CODE      TO RPT-DT-DEPT
           MOVE EMP-JOB-TITLE      TO RPT-DT-TITLE
           MOVE EMP-JOB-GRADE      TO RPT-DT-GRADE

      * Format hire date
           STRING EMP-HIRE-DATE(5:2) '/'
                  EMP-HIRE-DATE(7:2) '/'
                  EMP-HIRE-DATE(1:4)
               DELIMITED BY SIZE
               INTO RPT-DT-HIRE
           END-STRING

           EVALUATE TRUE
               WHEN EMP-ACTIVE
                   MOVE 'ACTIVE' TO RPT-DT-STATUS
               WHEN EMP-INACTIVE
                   MOVE 'INACTV' TO RPT-DT-STATUS
               WHEN EMP-TERMINATED
                   MOVE 'TERMED' TO RPT-DT-STATUS
               WHEN EMP-ON-LEAVE
                   MOVE 'LEAVE'  TO RPT-DT-STATUS
           END-EVALUATE

           MOVE EMP-ANNUAL-SALARY TO RPT-DT-SALARY

           WRITE REPORT-LINE FROM RPT-DETAIL-LINE
           ADD 1 TO WS-LINE-COUNT
           .

       2100-EXIT.
           EXIT.

      ******************************************************************
      * 2200 - DEPARTMENT CONTROL BREAK
      ******************************************************************
       2200-DEPT-BREAK.

           MOVE SPACES TO REPORT-LINE
           WRITE REPORT-LINE

           MOVE WS-DEPT-NAME-SAVE  TO RPT-DPT-NAME
           MOVE WS-DEPT-EMPS       TO RPT-DPT-COUNT
           MOVE WS-DEPT-SAL-TOTAL  TO RPT-DPT-SAL-TOT

           WRITE REPORT-LINE FROM RPT-DEPT-TOTAL

           MOVE SPACES TO REPORT-LINE
           WRITE REPORT-LINE

           ADD 3 TO WS-LINE-COUNT
           MOVE ZEROS TO WS-DEPT-EMPS
           MOVE ZEROS TO WS-DEPT-SAL-TOTAL
           .

      ******************************************************************
      * 2300 - GET DEPARTMENT NAME
      ******************************************************************
       2300-GET-DEPT-NAME.

           MOVE EMP-DEPT-CODE TO DEPT-CODE

           READ DPTFILE
               KEY IS DEPT-CODE

           IF WS-DPT-STATUS = '00'
               MOVE DEPT-NAME TO WS-DEPT-NAME-SAVE
           ELSE
               MOVE 'UNKNOWN DEPARTMENT' TO WS-DEPT-NAME-SAVE
           END-IF
           .

      ******************************************************************
      * 3000 - FINALIZE - PRINT TOTALS AND CLOSE FILES
      ******************************************************************
       3000-FINALIZE.

      * Print last department total
           IF WS-DEPT-SAVE NOT = SPACES
               PERFORM 2200-DEPT-BREAK
           END-IF

      * Print grand totals
           MOVE SPACES TO REPORT-LINE
           WRITE REPORT-LINE
           WRITE REPORT-LINE

           MOVE WS-TOTAL-EMPS      TO RPT-GT-TOTAL
           MOVE WS-ACTIVE-EMPS     TO RPT-GT-ACTIVE
           MOVE WS-INACTIVE-EMPS   TO RPT-GT-INACTIVE
           MOVE WS-GRAND-SAL-TOTAL TO RPT-GT-SAL-TOT

           WRITE REPORT-LINE FROM RPT-GRAND-TOTAL

           CLOSE EMPFILE
                 DPTFILE
                 RPTFILE
                 PARMFILE

           DISPLAY 'HRRPT001 COMPLETED SUCCESSFULLY'
           DISPLAY 'TOTAL EMPLOYEES PROCESSED: ' WS-TOTAL-EMPS
           MOVE 0 TO RETURN-CODE
           .

      ******************************************************************
      * 8000 - PRINT PAGE HEADERS
      ******************************************************************
       8000-PRINT-HEADERS.

           ADD 1 TO WS-PAGE-NUM
           MOVE WS-DISPLAY-DATE TO RPT-H1-DATE
           MOVE WS-PAGE-NUM     TO RPT-H1-PAGE

           WRITE REPORT-LINE FROM RPT-HEADER-1
               AFTER ADVANCING PAGE
           WRITE REPORT-LINE FROM RPT-HEADER-2

           IF FILTER-BY-DEPT
               STRING 'FILTERED BY DEPARTMENT: '
                      WS-FILTER-DEPT
                   DELIMITED BY SIZE
                   INTO RPT-H3-FILTER
               END-STRING
               WRITE REPORT-LINE FROM RPT-HEADER-3
           ELSE
               MOVE 'ALL DEPARTMENTS' TO RPT-H3-FILTER
               WRITE REPORT-LINE FROM RPT-HEADER-3
           END-IF

           MOVE SPACES TO REPORT-LINE
           WRITE REPORT-LINE
           WRITE REPORT-LINE FROM RPT-COL-HDR-1
           WRITE REPORT-LINE FROM RPT-COL-HDR-2
           MOVE 7 TO WS-LINE-COUNT
           .
