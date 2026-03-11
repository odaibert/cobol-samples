       IDENTIFICATION DIVISION.
       PROGRAM-ID. HRLOAD01.
      ******************************************************************
      * HRLOAD01 - EMPLOYEE MASTER FILE LOAD
      *
      * BATCH PROGRAM - Run via JCL
      *
      * FUNCTION: Loads employee records from a flat file (CSV-like)
      *           into the Employee Master VSAM KSDS file.
      *           Supports INSERT and UPDATE modes.
      *           Validates data and produces an exception report.
      *
      * FILES:    EMPFILE  - Employee Master VSAM KSDS (Output)
      *           INFILE   - Input Flat File (QSAM, LRECL=500)
      *           RPTFILE  - Exception Report (QSAM, LRECL=133)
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
               ACCESS MODE IS RANDOM
               RECORD KEY IS EMP-ID
               FILE STATUS IS WS-EMP-STATUS.

           SELECT INFILE
               ASSIGN TO INFILE
               ORGANIZATION IS SEQUENTIAL
               FILE STATUS IS WS-IN-STATUS.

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

       FD  INFILE
           RECORDING MODE IS F
           RECORD CONTAINS 500 CHARACTERS.
       01  INPUT-RECORD            PIC X(500).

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
           05  WS-IN-STATUS        PIC X(02).
           05  WS-RPT-STATUS       PIC X(02).
           05  WS-PARM-STATUS      PIC X(02).

       01  WS-FLAGS.
           05  WS-EOF-FLAG         PIC X(01) VALUE 'N'.
               88  END-OF-FILE     VALUE 'Y'.
               88  NOT-END-OF-FILE VALUE 'N'.
           05  WS-VALID-FLAG       PIC X(01) VALUE 'Y'.
               88  DATA-IS-VALID   VALUE 'Y'.
               88  DATA-NOT-VALID  VALUE 'N'.
           05  WS-MODE-FLAG        PIC X(01) VALUE 'I'.
               88  INSERT-MODE     VALUE 'I'.
               88  UPDATE-MODE     VALUE 'U'.
               88  UPSERT-MODE     VALUE 'B'.

       01  WS-PARM-DATA.
           05  WS-PARM-KEYWORD     PIC X(08).
           05  FILLER              PIC X(01).
           05  WS-PARM-VALUE       PIC X(71).

       01  WS-COUNTERS.
           05  WS-RECORDS-READ     PIC 9(08) VALUE ZEROS.
           05  WS-RECORDS-LOADED   PIC 9(08) VALUE ZEROS.
           05  WS-RECORDS-UPDATED  PIC 9(08) VALUE ZEROS.
           05  WS-RECORDS-ERROR    PIC 9(08) VALUE ZEROS.
           05  WS-RECORDS-SKIPPED  PIC 9(08) VALUE ZEROS.
           05  WS-LINE-COUNT       PIC 9(02) VALUE 99.
           05  WS-PAGE-NUM         PIC 9(04) VALUE ZEROS.

       01  WS-DATE-FIELDS.
           05  WS-CURRENT-DATE     PIC X(08).
           05  WS-CURRENT-TIME     PIC X(06).
           05  WS-DISPLAY-DATE     PIC X(10).

       01  WS-INPUT-EMPLOYEE.
           05  WS-IN-EMP-ID        PIC X(06).
           05  WS-IN-LAST-NAME     PIC X(25).
           05  WS-IN-FIRST-NAME    PIC X(20).
           05  WS-IN-MIDDLE-INIT   PIC X(01).
           05  WS-IN-SSN           PIC X(09).
           05  WS-IN-DOB           PIC X(08).
           05  WS-IN-GENDER        PIC X(01).
           05  WS-IN-MARITAL       PIC X(01).
           05  WS-IN-ADDR-1        PIC X(30).
           05  WS-IN-ADDR-2        PIC X(30).
           05  WS-IN-CITY          PIC X(20).
           05  WS-IN-STATE         PIC X(02).
           05  WS-IN-ZIP           PIC X(10).
           05  WS-IN-PHONE-HOME    PIC X(10).
           05  WS-IN-PHONE-CELL    PIC X(10).
           05  WS-IN-EMAIL         PIC X(40).
           05  WS-IN-DEPT-CODE     PIC X(04).
           05  WS-IN-JOB-TITLE     PIC X(30).
           05  WS-IN-JOB-GRADE     PIC X(02).
           05  WS-IN-HIRE-DATE     PIC X(08).
           05  WS-IN-STATUS        PIC X(01).
           05  WS-IN-SUPERVISOR    PIC X(06).
           05  WS-IN-LOCATION      PIC X(04).
           05  WS-IN-PAY-TYPE      PIC X(01).
           05  WS-IN-SALARY        PIC X(11).
           05  WS-IN-HOURLY-RATE   PIC X(07).
           05  WS-IN-PAY-FREQ      PIC X(01).
           05  WS-IN-FED-EXEMPT    PIC X(02).
           05  WS-IN-STATE-EXEMPT  PIC X(02).
           05  WS-IN-401K-PCT      PIC X(05).
           05  WS-IN-HEALTH        PIC X(02).
           05  WS-IN-DENTAL        PIC X(01).
           05  WS-IN-VISION        PIC X(01).
           05  FILLER              PIC X(80).

       01  WS-ERROR-MSG            PIC X(60) VALUE SPACES.

      * Exception report lines
       01  RPT-HEADER.
           05  FILLER              PIC X(01) VALUE '1'.
           05  FILLER              PIC X(40)
               VALUE '  HRLOAD01 - EMPLOYEE LOAD EXCEPTION RPT'.
           05  FILLER              PIC X(50) VALUE SPACES.
           05  FILLER              PIC X(07) VALUE 'DATE: '.
           05  RPT-H-DATE          PIC X(10).
           05  FILLER              PIC X(25) VALUE SPACES.

       01  RPT-DETAIL.
           05  FILLER              PIC X(01) VALUE ' '.
           05  RPT-DT-RECNUM       PIC Z(7)9.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-EMPID        PIC X(06).
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-NAME         PIC X(30).
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-ACTION       PIC X(08).
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-MSG          PIC X(60).
           05  FILLER              PIC X(15) VALUE SPACES.

       01  RPT-SUMMARY.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(30)
               VALUE '--- LOAD SUMMARY ---'.
           05  FILLER              PIC X(102) VALUE SPACES.

       01  RPT-SUM-LINE.
           05  FILLER              PIC X(01) VALUE ' '.
           05  RPT-SUM-LABEL       PIC X(25).
           05  RPT-SUM-VALUE       PIC Z(7)9.
           05  FILLER              PIC X(99) VALUE SPACES.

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
           MOVE FUNCTION CURRENT-DATE(9:6) TO WS-CURRENT-TIME

           OPEN I-O    EMPFILE
                INPUT  INFILE
                       PARMFILE
                OUTPUT RPTFILE

           IF WS-EMP-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING EMPLOYEE FILE: ' WS-EMP-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF

           IF WS-IN-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING INPUT FILE: ' WS-IN-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF

      * Read parameters
           READ PARMFILE INTO WS-PARM-DATA
               AT END
                   CONTINUE
               NOT AT END
                   EVALUATE WS-PARM-KEYWORD
                       WHEN 'MODE    '
                           MOVE WS-PARM-VALUE(1:1) TO WS-MODE-FLAG
                   END-EVALUATE
           END-READ

           DISPLAY 'HRLOAD01 STARTING'
           EVALUATE TRUE
               WHEN INSERT-MODE
                   DISPLAY 'MODE: INSERT ONLY'
               WHEN UPDATE-MODE
                   DISPLAY 'MODE: UPDATE ONLY'
               WHEN UPSERT-MODE
                   DISPLAY 'MODE: UPSERT (INSERT OR UPDATE)'
           END-EVALUATE
           .

      ******************************************************************
      * 2000 - PROCESS INPUT RECORDS
      ******************************************************************
       2000-PROCESS-RECORDS.

           READ INFILE INTO WS-INPUT-EMPLOYEE
               AT END
                   SET END-OF-FILE TO TRUE
               NOT AT END
                   ADD 1 TO WS-RECORDS-READ
                   PERFORM 2100-PROCESS-ONE-RECORD
           END-READ
           .

      ******************************************************************
      * 2100 - PROCESS ONE INPUT RECORD
      ******************************************************************
       2100-PROCESS-ONE-RECORD.

           SET DATA-IS-VALID TO TRUE
           PERFORM 2200-VALIDATE-INPUT

           IF NOT DATA-IS-VALID
               ADD 1 TO WS-RECORDS-ERROR
               PERFORM 8000-WRITE-EXCEPTION
               GO TO 2100-EXIT
           END-IF

           PERFORM 2300-BUILD-EMPLOYEE-RECORD

           EVALUATE TRUE
               WHEN INSERT-MODE
                   PERFORM 2400-INSERT-RECORD
               WHEN UPDATE-MODE
                   PERFORM 2500-UPDATE-RECORD
               WHEN UPSERT-MODE
                   PERFORM 2600-UPSERT-RECORD
           END-EVALUATE
           .

       2100-EXIT.
           EXIT.

      ******************************************************************
      * 2200 - VALIDATE INPUT DATA
      ******************************************************************
       2200-VALIDATE-INPUT.

           IF WS-IN-EMP-ID = SPACES OR LOW-VALUES
               MOVE 'EMPLOYEE ID IS BLANK' TO WS-ERROR-MSG
               SET DATA-NOT-VALID TO TRUE
               GO TO 2200-EXIT
           END-IF

           IF WS-IN-LAST-NAME = SPACES
               MOVE 'LAST NAME IS BLANK' TO WS-ERROR-MSG
               SET DATA-NOT-VALID TO TRUE
               GO TO 2200-EXIT
           END-IF

           IF WS-IN-SSN = SPACES
               MOVE 'SSN IS BLANK' TO WS-ERROR-MSG
               SET DATA-NOT-VALID TO TRUE
               GO TO 2200-EXIT
           END-IF

           IF WS-IN-STATUS NOT = 'A' AND 'I' AND 'T' AND 'L'
               MOVE 'INVALID STATUS CODE' TO WS-ERROR-MSG
               SET DATA-NOT-VALID TO TRUE
               GO TO 2200-EXIT
           END-IF

           IF WS-IN-PAY-TYPE NOT = 'S' AND 'H'
               MOVE 'INVALID PAY TYPE' TO WS-ERROR-MSG
               SET DATA-NOT-VALID TO TRUE
               GO TO 2200-EXIT
           END-IF
           .

       2200-EXIT.
           EXIT.

      ******************************************************************
      * 2300 - BUILD EMPLOYEE RECORD FROM INPUT
      ******************************************************************
       2300-BUILD-EMPLOYEE-RECORD.

           INITIALIZE EMPLOYEE-RECORD
           MOVE WS-IN-EMP-ID       TO EMP-ID
           MOVE WS-IN-LAST-NAME    TO EMP-LAST-NAME
           MOVE WS-IN-FIRST-NAME   TO EMP-FIRST-NAME
           MOVE WS-IN-MIDDLE-INIT  TO EMP-MIDDLE-INIT
           MOVE WS-IN-SSN          TO EMP-SSN
           MOVE WS-IN-DOB          TO EMP-DATE-OF-BIRTH
           MOVE WS-IN-GENDER       TO EMP-GENDER
           MOVE WS-IN-MARITAL      TO EMP-MARITAL-STATUS

           MOVE WS-IN-ADDR-1       TO EMP-STREET-ADDR-1
           MOVE WS-IN-ADDR-2       TO EMP-STREET-ADDR-2
           MOVE WS-IN-CITY         TO EMP-CITY
           MOVE WS-IN-STATE        TO EMP-STATE
           MOVE WS-IN-ZIP          TO EMP-ZIP-CODE
           MOVE WS-IN-PHONE-HOME   TO EMP-PHONE-HOME
           MOVE WS-IN-PHONE-CELL   TO EMP-PHONE-CELL
           MOVE WS-IN-EMAIL        TO EMP-EMAIL

           MOVE WS-IN-DEPT-CODE    TO EMP-DEPT-CODE
           MOVE WS-IN-JOB-TITLE    TO EMP-JOB-TITLE
           MOVE WS-IN-JOB-GRADE    TO EMP-JOB-GRADE
           MOVE WS-IN-HIRE-DATE    TO EMP-HIRE-DATE
           MOVE WS-IN-STATUS       TO EMP-STATUS
           MOVE WS-IN-SUPERVISOR   TO EMP-SUPERVISOR-ID
           MOVE WS-IN-LOCATION     TO EMP-LOCATION-CODE
           MOVE WS-IN-PAY-TYPE     TO EMP-PAY-TYPE

           COMPUTE EMP-ANNUAL-SALARY =
               FUNCTION NUMVAL(WS-IN-SALARY)
           COMPUTE EMP-HOURLY-RATE =
               FUNCTION NUMVAL(WS-IN-HOURLY-RATE)

           MOVE WS-IN-PAY-FREQ     TO EMP-PAY-FREQUENCY
           COMPUTE EMP-FED-EXEMPTIONS =
               FUNCTION NUMVAL(WS-IN-FED-EXEMPT)
           COMPUTE EMP-STATE-EXEMPTIONS =
               FUNCTION NUMVAL(WS-IN-STATE-EXEMPT)
           COMPUTE EMP-401K-PCT =
               FUNCTION NUMVAL(WS-IN-401K-PCT)
           MOVE WS-IN-HEALTH       TO EMP-HEALTH-PLAN
           MOVE WS-IN-DENTAL       TO EMP-DENTAL-PLAN
           MOVE WS-IN-VISION       TO EMP-VISION-PLAN

      * Audit fields
           MOVE WS-CURRENT-DATE    TO EMP-CREATED-DATE
           MOVE 'HRLOAD01'         TO EMP-CREATED-BY
           MOVE WS-CURRENT-DATE    TO EMP-UPDATED-DATE
           MOVE 'HRLOAD01'         TO EMP-UPDATED-BY
           .

      ******************************************************************
      * 2400 - INSERT RECORD (WRITE)
      ******************************************************************
       2400-INSERT-RECORD.

           WRITE EMPLOYEE-RECORD
           EVALUATE WS-EMP-STATUS
               WHEN '00'
                   ADD 1 TO WS-RECORDS-LOADED
               WHEN '22'
                   MOVE 'DUPLICATE - RECORD EXISTS' TO WS-ERROR-MSG
                   ADD 1 TO WS-RECORDS-SKIPPED
                   PERFORM 8000-WRITE-EXCEPTION
               WHEN OTHER
                   STRING 'WRITE ERROR STATUS: ' WS-EMP-STATUS
                       DELIMITED BY SIZE INTO WS-ERROR-MSG
                   END-STRING
                   ADD 1 TO WS-RECORDS-ERROR
                   PERFORM 8000-WRITE-EXCEPTION
           END-EVALUATE
           .

      ******************************************************************
      * 2500 - UPDATE RECORD (REWRITE)
      ******************************************************************
       2500-UPDATE-RECORD.

           READ EMPFILE
               KEY IS EMP-ID

           IF WS-EMP-STATUS = '00'
               REWRITE EMPLOYEE-RECORD
               IF WS-EMP-STATUS = '00'
                   ADD 1 TO WS-RECORDS-UPDATED
               ELSE
                   STRING 'REWRITE ERROR STATUS: ' WS-EMP-STATUS
                       DELIMITED BY SIZE INTO WS-ERROR-MSG
                   END-STRING
                   ADD 1 TO WS-RECORDS-ERROR
                   PERFORM 8000-WRITE-EXCEPTION
               END-IF
           ELSE
               MOVE 'RECORD NOT FOUND FOR UPDATE' TO WS-ERROR-MSG
               ADD 1 TO WS-RECORDS-SKIPPED
               PERFORM 8000-WRITE-EXCEPTION
           END-IF
           .

      ******************************************************************
      * 2600 - UPSERT RECORD (INSERT OR UPDATE)
      ******************************************************************
       2600-UPSERT-RECORD.

           READ EMPFILE
               KEY IS EMP-ID

           IF WS-EMP-STATUS = '00'
               REWRITE EMPLOYEE-RECORD
               IF WS-EMP-STATUS = '00'
                   ADD 1 TO WS-RECORDS-UPDATED
               ELSE
                   STRING 'REWRITE ERROR: ' WS-EMP-STATUS
                       DELIMITED BY SIZE INTO WS-ERROR-MSG
                   END-STRING
                   ADD 1 TO WS-RECORDS-ERROR
                   PERFORM 8000-WRITE-EXCEPTION
               END-IF
           ELSE
               WRITE EMPLOYEE-RECORD
               IF WS-EMP-STATUS = '00'
                   ADD 1 TO WS-RECORDS-LOADED
               ELSE
                   STRING 'WRITE ERROR: ' WS-EMP-STATUS
                       DELIMITED BY SIZE INTO WS-ERROR-MSG
                   END-STRING
                   ADD 1 TO WS-RECORDS-ERROR
                   PERFORM 8000-WRITE-EXCEPTION
               END-IF
           END-IF
           .

      ******************************************************************
      * 3000 - FINALIZE
      ******************************************************************
       3000-FINALIZE.

      * Write summary to exception report
           WRITE REPORT-LINE FROM RPT-SUMMARY

           MOVE 'RECORDS READ:       ' TO RPT-SUM-LABEL
           MOVE WS-RECORDS-READ TO RPT-SUM-VALUE
           WRITE REPORT-LINE FROM RPT-SUM-LINE

           MOVE 'RECORDS LOADED:     ' TO RPT-SUM-LABEL
           MOVE WS-RECORDS-LOADED TO RPT-SUM-VALUE
           WRITE REPORT-LINE FROM RPT-SUM-LINE

           MOVE 'RECORDS UPDATED:    ' TO RPT-SUM-LABEL
           MOVE WS-RECORDS-UPDATED TO RPT-SUM-VALUE
           WRITE REPORT-LINE FROM RPT-SUM-LINE

           MOVE 'RECORDS IN ERROR:   ' TO RPT-SUM-LABEL
           MOVE WS-RECORDS-ERROR TO RPT-SUM-VALUE
           WRITE REPORT-LINE FROM RPT-SUM-LINE

           MOVE 'RECORDS SKIPPED:    ' TO RPT-SUM-LABEL
           MOVE WS-RECORDS-SKIPPED TO RPT-SUM-VALUE
           WRITE REPORT-LINE FROM RPT-SUM-LINE

           CLOSE EMPFILE
                 INFILE
                 RPTFILE
                 PARMFILE

           DISPLAY 'HRLOAD01 COMPLETED'
           DISPLAY '  RECORDS READ:    ' WS-RECORDS-READ
           DISPLAY '  RECORDS LOADED:  ' WS-RECORDS-LOADED
           DISPLAY '  RECORDS UPDATED: ' WS-RECORDS-UPDATED
           DISPLAY '  RECORDS ERROR:   ' WS-RECORDS-ERROR
           DISPLAY '  RECORDS SKIPPED: ' WS-RECORDS-SKIPPED

           IF WS-RECORDS-ERROR > 0
               MOVE 4 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF
           .

      ******************************************************************
      * 8000 - WRITE EXCEPTION TO REPORT
      ******************************************************************
       8000-WRITE-EXCEPTION.

           IF WS-LINE-COUNT >= 55
               PERFORM 8100-PRINT-EXCEPTION-HEADER
           END-IF

           MOVE WS-RECORDS-READ TO RPT-DT-RECNUM
           MOVE WS-IN-EMP-ID    TO RPT-DT-EMPID

           STRING WS-IN-LAST-NAME DELIMITED BY SPACES
                  ', '            DELIMITED BY SIZE
                  WS-IN-FIRST-NAME DELIMITED BY SPACES
               INTO RPT-DT-NAME
           END-STRING

           EVALUATE TRUE
               WHEN INSERT-MODE
                   MOVE 'INSERT' TO RPT-DT-ACTION
               WHEN UPDATE-MODE
                   MOVE 'UPDATE' TO RPT-DT-ACTION
               WHEN UPSERT-MODE
                   MOVE 'UPSERT' TO RPT-DT-ACTION
           END-EVALUATE

           MOVE WS-ERROR-MSG TO RPT-DT-MSG
           WRITE REPORT-LINE FROM RPT-DETAIL
           ADD 1 TO WS-LINE-COUNT
           MOVE SPACES TO WS-ERROR-MSG
           .

      ******************************************************************
      * 8100 - PRINT EXCEPTION REPORT HEADER
      ******************************************************************
       8100-PRINT-EXCEPTION-HEADER.

           ADD 1 TO WS-PAGE-NUM
           MOVE WS-CURRENT-DATE TO RPT-H-DATE
           WRITE REPORT-LINE FROM RPT-HEADER
               AFTER ADVANCING PAGE
           MOVE SPACES TO REPORT-LINE
           WRITE REPORT-LINE
           MOVE 2 TO WS-LINE-COUNT
           .
