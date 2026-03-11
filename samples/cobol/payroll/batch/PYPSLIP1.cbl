       IDENTIFICATION DIVISION.
       PROGRAM-ID. PYPSLIP1.
      ******************************************************************
      * PYPSLIP1 - PAYSLIP GENERATION PROGRAM
      *
      * BATCH PROGRAM - Run via JCL
      *
      * FUNCTION: Generates formatted payslips for all employees
      *           with calculated payroll records for a given period.
      *           Each payslip includes earnings breakdown, tax
      *           details, deductions, YTD totals, and net pay.
      *
      * FILES:    EMPFILE  - Employee Master VSAM KSDS (Input)
      *           PAYFILE  - Payroll Current VSAM KSDS (Input)
      *           SLIPFILE - Payslip Output (QSAM, LRECL=133)
      *           PARMFILE - Parameters (pay period)
      *
      * DATE:     2024-01-15
      * AUTHOR:   PAYROLL SYSTEMS TEAM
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

           SELECT PAYFILE
               ASSIGN TO PAYFILE
               ORGANIZATION IS INDEXED
               ACCESS MODE IS SEQUENTIAL
               RECORD KEY IS PAY-KEY
               FILE STATUS IS WS-PAY-STATUS.

           SELECT SLIPFILE
               ASSIGN TO SLIPFILE
               ORGANIZATION IS SEQUENTIAL
               FILE STATUS IS WS-SLIP-STATUS.

           SELECT PARMFILE
               ASSIGN TO PARMFILE
               ORGANIZATION IS SEQUENTIAL
               FILE STATUS IS WS-PARM-STATUS.

       DATA DIVISION.
       FILE SECTION.

       FD  EMPFILE.
           COPY EMPRECRD.

       FD  PAYFILE.
           COPY PAYRECRD.

       FD  SLIPFILE
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS
           RECORD CONTAINS 133 CHARACTERS.
       01  SLIP-LINE               PIC X(133).

       FD  PARMFILE
           RECORDING MODE IS F
           RECORD CONTAINS 80 CHARACTERS.
       01  PARM-RECORD             PIC X(80).

       WORKING-STORAGE SECTION.

       01  WS-FILE-STATUS.
           05  WS-EMP-STATUS       PIC X(02).
           05  WS-PAY-STATUS       PIC X(02).
           05  WS-SLIP-STATUS      PIC X(02).
           05  WS-PARM-STATUS      PIC X(02).

       01  WS-FLAGS.
           05  WS-EOF-FLAG         PIC X(01) VALUE 'N'.
               88  END-OF-FILE     VALUE 'Y'.

       01  WS-PARM-DATA.
           05  WS-PARM-KEYWORD     PIC X(08).
           05  FILLER              PIC X(01).
           05  WS-PARM-VALUE       PIC X(71).

       01  WS-PAY-PERIOD-END       PIC X(08) VALUE SPACES.

       01  WS-COUNTERS.
           05  WS-RECORDS-READ     PIC 9(06) VALUE ZEROS.
           05  WS-SLIPS-PRINTED    PIC 9(06) VALUE ZEROS.
           05  WS-RECORDS-SKIP     PIC 9(06) VALUE ZEROS.

       01  WS-DATE-FIELDS.
           05  WS-CURRENT-DATE     PIC X(08).
           05  WS-FORMATTED-DATE   PIC X(10).

       01  WS-EDIT-FIELDS.
           05  WS-EDIT-AMT         PIC $$$,$$$,$$9.99.
           05  WS-EDIT-HOURS       PIC ZZ9.99.
           05  WS-EDIT-RATE        PIC $$,$$9.99.
           05  WS-EDIT-PCT         PIC Z9.99.
           05  WS-EDIT-CHK         PIC 9(08).

      ******************************************************************
      * PAYSLIP FORMAT LINES
      ******************************************************************

      * Separator line
       01  SLIP-SEPARATOR.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(80) VALUE ALL '='.
           05  FILLER              PIC X(52) VALUE SPACES.

      * Company header
       01  SLIP-COMPANY.
           05  FILLER              PIC X(01) VALUE '1'.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(60)
               VALUE 'ACME CORPORATION - EMPLOYEE PAYSLIP'.
           05  FILLER              PIC X(67) VALUE SPACES.

      * Period info
       01  SLIP-PERIOD.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(12) VALUE 'PAY PERIOD: '.
           05  SLIP-PER-START      PIC X(10).
           05  FILLER              PIC X(04) VALUE ' TO '.
           05  SLIP-PER-END        PIC X(10).
           05  FILLER              PIC X(10) VALUE SPACES.
           05  FILLER              PIC X(12) VALUE 'CHECK DATE: '.
           05  SLIP-CHK-DATE       PIC X(10).
           05  FILLER              PIC X(08) VALUE SPACES.
           05  FILLER              PIC X(07) VALUE 'CHECK# '.
           05  SLIP-CHK-NUM        PIC 9(08).
           05  FILLER              PIC X(36) VALUE SPACES.

      * Employee info
       01  SLIP-EMPLOYEE.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(10) VALUE 'EMPLOYEE: '.
           05  SLIP-EMP-ID         PIC X(06).
           05  FILLER              PIC X(03) VALUE ' - '.
           05  SLIP-EMP-NAME       PIC X(46).
           05  FILLER              PIC X(62) VALUE SPACES.

       01  SLIP-EMP-DETAIL.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(06) VALUE 'DEPT: '.
           05  SLIP-DEPT           PIC X(04).
           05  FILLER              PIC X(03) VALUE SPACES.
           05  FILLER              PIC X(07) VALUE 'TITLE: '.
           05  SLIP-TITLE          PIC X(30).
           05  FILLER              PIC X(03) VALUE SPACES.
           05  FILLER              PIC X(06) VALUE 'TYPE: '.
           05  SLIP-PAY-TYPE       PIC X(08).
           05  FILLER              PIC X(60) VALUE SPACES.

      * Section headers
       01  SLIP-SECTION-HDR.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  SLIP-SEC-TITLE      PIC X(30).
           05  FILLER              PIC X(97) VALUE SPACES.

      * Earnings detail
       01  SLIP-EARN-LINE.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(10) VALUE SPACES.
           05  SLIP-EARN-DESC      PIC X(25).
           05  FILLER              PIC X(03) VALUE SPACES.
           05  SLIP-EARN-HOURS     PIC X(07).
           05  FILLER              PIC X(03) VALUE SPACES.
           05  SLIP-EARN-RATE      PIC X(09).
           05  FILLER              PIC X(03) VALUE SPACES.
           05  SLIP-EARN-AMT       PIC X(14).
           05  FILLER              PIC X(58) VALUE SPACES.

      * Tax detail
       01  SLIP-TAX-LINE.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(10) VALUE SPACES.
           05  SLIP-TAX-DESC       PIC X(25).
           05  FILLER              PIC X(03) VALUE SPACES.
           05  SLIP-TAX-CURRENT    PIC X(14).
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(05) VALUE 'YTD: '.
           05  SLIP-TAX-YTD        PIC X(14).
           05  FILLER              PIC X(51) VALUE SPACES.

      * Deduction detail
       01  SLIP-DEDUCT-LINE.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(10) VALUE SPACES.
           05  SLIP-DED-DESC       PIC X(25).
           05  FILLER              PIC X(03) VALUE SPACES.
           05  SLIP-DED-AMT        PIC X(14).
           05  FILLER              PIC X(80) VALUE SPACES.

      * Total lines
       01  SLIP-TOTAL-LINE.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  SLIP-TOT-DESC       PIC X(30).
           05  FILLER              PIC X(03) VALUE SPACES.
           05  SLIP-TOT-CURRENT    PIC $$$,$$$,$$9.99.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(05) VALUE 'YTD: '.
           05  SLIP-TOT-YTD        PIC $$$,$$$,$$9.99.
           05  FILLER              PIC X(47) VALUE SPACES.

      * Direct deposit info
       01  SLIP-DD-LINE.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(16) VALUE 'DIRECT DEPOSIT: '.
           05  SLIP-DD-FLAG        PIC X(03).
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(09) VALUE 'ROUTING: '.
           05  SLIP-DD-ROUTING     PIC X(09).
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(09) VALUE 'ACCOUNT: '.
           05  SLIP-DD-ACCT        PIC X(17).
           05  FILLER              PIC X(49) VALUE SPACES.

       01  SLIP-BLANK-LINE.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(132) VALUE SPACES.

       PROCEDURE DIVISION.
      ******************************************************************
      * MAIN LOGIC
      ******************************************************************
       0000-MAIN-LOGIC.

           PERFORM 1000-INITIALIZE
           PERFORM 2000-PROCESS-PAYROLL
               UNTIL END-OF-FILE
           PERFORM 3000-FINALIZE
           STOP RUN
           .

      ******************************************************************
      * 1000 - INITIALIZE
      ******************************************************************
       1000-INITIALIZE.

           MOVE FUNCTION CURRENT-DATE(1:8) TO WS-CURRENT-DATE

           OPEN INPUT  EMPFILE
                       PAYFILE
                       PARMFILE
                OUTPUT SLIPFILE

      * Read parameters
           READ PARMFILE INTO WS-PARM-DATA
               AT END
                   CONTINUE
               NOT AT END
                   IF WS-PARM-KEYWORD = 'PERIOD  '
                       MOVE WS-PARM-VALUE(1:8)
                           TO WS-PAY-PERIOD-END
                   END-IF
           END-READ

           IF WS-PAY-PERIOD-END = SPACES
               DISPLAY 'ERROR: PAY PERIOD NOT SPECIFIED'
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF

           DISPLAY 'PYPSLIP1 STARTING'
           DISPLAY '  PAY PERIOD: ' WS-PAY-PERIOD-END
           .

      ******************************************************************
      * 2000 - READ AND PROCESS PAYROLL RECORDS
      ******************************************************************
       2000-PROCESS-PAYROLL.

           READ PAYFILE
               AT END
                   SET END-OF-FILE TO TRUE
               NOT AT END
                   ADD 1 TO WS-RECORDS-READ
                   PERFORM 2100-PROCESS-ONE-RECORD
           END-READ
           .

      ******************************************************************
      * 2100 - PROCESS ONE PAYROLL RECORD
      ******************************************************************
       2100-PROCESS-ONE-RECORD.

      * Only process calculated/approved records for the target period
           IF PAY-PENDING OR PAY-VOIDED
               ADD 1 TO WS-RECORDS-SKIP
               GO TO 2100-EXIT
           END-IF

           IF PAY-PERIOD-END NOT = WS-PAY-PERIOD-END
               ADD 1 TO WS-RECORDS-SKIP
               GO TO 2100-EXIT
           END-IF

      * Get employee master record
           MOVE PAY-EMP-ID TO EMP-ID
           READ EMPFILE KEY IS EMP-ID

           IF WS-EMP-STATUS NOT = '00'
               DISPLAY 'EMPLOYEE NOT FOUND: ' PAY-EMP-ID
               ADD 1 TO WS-RECORDS-SKIP
               GO TO 2100-EXIT
           END-IF

      * Generate payslip
           PERFORM 5000-PRINT-PAYSLIP
           ADD 1 TO WS-SLIPS-PRINTED
           .

       2100-EXIT.
           EXIT.

      ******************************************************************
      * 5000 - PRINT PAYSLIP FOR ONE EMPLOYEE
      ******************************************************************
       5000-PRINT-PAYSLIP.

      * Company header and separator
           WRITE SLIP-LINE FROM SLIP-COMPANY
           WRITE SLIP-LINE FROM SLIP-SEPARATOR

      * Period information
           PERFORM 8000-FORMAT-DATE-FIELD
           MOVE PAY-CHECK-NUMBER TO SLIP-CHK-NUM

           STRING PAY-PERIOD-START(5:2) '/'
                  PAY-PERIOD-START(7:2) '/'
                  PAY-PERIOD-START(1:4)
               DELIMITED BY SIZE INTO SLIP-PER-START
           END-STRING

           STRING PAY-PERIOD-END(5:2) '/'
                  PAY-PERIOD-END(7:2) '/'
                  PAY-PERIOD-END(1:4)
               DELIMITED BY SIZE INTO SLIP-PER-END
           END-STRING

           STRING PAY-CHECK-DATE(5:2) '/'
                  PAY-CHECK-DATE(7:2) '/'
                  PAY-CHECK-DATE(1:4)
               DELIMITED BY SIZE INTO SLIP-CHK-DATE
           END-STRING

           WRITE SLIP-LINE FROM SLIP-PERIOD

      * Employee information
           MOVE PAY-EMP-ID TO SLIP-EMP-ID
           STRING EMP-LAST-NAME DELIMITED BY SPACES
                  ', '          DELIMITED BY SIZE
                  EMP-FIRST-NAME DELIMITED BY SPACES
                  ' '           DELIMITED BY SIZE
                  EMP-MIDDLE-INIT DELIMITED BY SPACES
               INTO SLIP-EMP-NAME
           END-STRING
           WRITE SLIP-LINE FROM SLIP-EMPLOYEE

           MOVE EMP-DEPT-CODE TO SLIP-DEPT
           MOVE EMP-JOB-TITLE TO SLIP-TITLE
           IF EMP-SALARIED
               MOVE 'SALARIED' TO SLIP-PAY-TYPE
           ELSE
               MOVE 'HOURLY'   TO SLIP-PAY-TYPE
           END-IF
           WRITE SLIP-LINE FROM SLIP-EMP-DETAIL

           WRITE SLIP-LINE FROM SLIP-BLANK-LINE

      * --- EARNINGS SECTION ---
           MOVE '--- EARNINGS ---' TO SLIP-SEC-TITLE
           WRITE SLIP-LINE FROM SLIP-SECTION-HDR

           IF EMP-SALARIED
               MOVE 'BASE SALARY' TO SLIP-EARN-DESC
               MOVE SPACES TO SLIP-EARN-HOURS
               MOVE SPACES TO SLIP-EARN-RATE
               MOVE PAY-REG-PAY TO WS-EDIT-AMT
               MOVE WS-EDIT-AMT TO SLIP-EARN-AMT
               WRITE SLIP-LINE FROM SLIP-EARN-LINE
           ELSE
               MOVE 'REGULAR HOURS' TO SLIP-EARN-DESC
               MOVE PAY-REG-HOURS TO WS-EDIT-HOURS
               MOVE WS-EDIT-HOURS TO SLIP-EARN-HOURS
               MOVE EMP-HOURLY-RATE TO WS-EDIT-RATE
               MOVE WS-EDIT-RATE TO SLIP-EARN-RATE
               MOVE PAY-REG-PAY TO WS-EDIT-AMT
               MOVE WS-EDIT-AMT TO SLIP-EARN-AMT
               WRITE SLIP-LINE FROM SLIP-EARN-LINE

               IF PAY-OT-HOURS > 0
                   MOVE 'OVERTIME (1.5X)' TO SLIP-EARN-DESC
                   MOVE PAY-OT-HOURS TO WS-EDIT-HOURS
                   MOVE WS-EDIT-HOURS TO SLIP-EARN-HOURS
                   COMPUTE WS-EDIT-RATE =
                       EMP-HOURLY-RATE * 1.5
                   MOVE WS-EDIT-RATE TO SLIP-EARN-RATE
                   MOVE PAY-OT-PAY TO WS-EDIT-AMT
                   MOVE WS-EDIT-AMT TO SLIP-EARN-AMT
                   WRITE SLIP-LINE FROM SLIP-EARN-LINE
               END-IF

               IF PAY-HOLIDAY-HOURS > 0
                   MOVE 'HOLIDAY (2.0X)' TO SLIP-EARN-DESC
                   MOVE PAY-HOLIDAY-HOURS TO WS-EDIT-HOURS
                   MOVE WS-EDIT-HOURS TO SLIP-EARN-HOURS
                   COMPUTE WS-EDIT-RATE =
                       EMP-HOURLY-RATE * 2
                   MOVE WS-EDIT-RATE TO SLIP-EARN-RATE
                   MOVE PAY-HOLIDAY-PAY TO WS-EDIT-AMT
                   MOVE WS-EDIT-AMT TO SLIP-EARN-AMT
                   WRITE SLIP-LINE FROM SLIP-EARN-LINE
               END-IF
           END-IF

           WRITE SLIP-LINE FROM SLIP-BLANK-LINE

      * --- TAXES SECTION ---
           MOVE '--- TAXES ---' TO SLIP-SEC-TITLE
           WRITE SLIP-LINE FROM SLIP-SECTION-HDR

           MOVE 'FEDERAL INCOME TAX' TO SLIP-TAX-DESC
           MOVE PAY-FED-TAX TO WS-EDIT-AMT
           MOVE WS-EDIT-AMT TO SLIP-TAX-CURRENT
           MOVE PAY-YTD-FED-TAX TO WS-EDIT-AMT
           MOVE WS-EDIT-AMT TO SLIP-TAX-YTD
           WRITE SLIP-LINE FROM SLIP-TAX-LINE

           MOVE 'STATE INCOME TAX' TO SLIP-TAX-DESC
           MOVE PAY-STATE-TAX TO WS-EDIT-AMT
           MOVE WS-EDIT-AMT TO SLIP-TAX-CURRENT
           MOVE PAY-YTD-STATE-TAX TO WS-EDIT-AMT
           MOVE WS-EDIT-AMT TO SLIP-TAX-YTD
           WRITE SLIP-LINE FROM SLIP-TAX-LINE

           MOVE 'FICA - SOCIAL SECURITY' TO SLIP-TAX-DESC
           MOVE PAY-FICA-SS TO WS-EDIT-AMT
           MOVE WS-EDIT-AMT TO SLIP-TAX-CURRENT
           MOVE PAY-YTD-FICA-SS TO WS-EDIT-AMT
           MOVE WS-EDIT-AMT TO SLIP-TAX-YTD
           WRITE SLIP-LINE FROM SLIP-TAX-LINE

           MOVE 'FICA - MEDICARE' TO SLIP-TAX-DESC
           MOVE PAY-FICA-MED TO WS-EDIT-AMT
           MOVE WS-EDIT-AMT TO SLIP-TAX-CURRENT
           MOVE PAY-YTD-FICA-MED TO WS-EDIT-AMT
           MOVE WS-EDIT-AMT TO SLIP-TAX-YTD
           WRITE SLIP-LINE FROM SLIP-TAX-LINE

           WRITE SLIP-LINE FROM SLIP-BLANK-LINE

      * --- DEDUCTIONS SECTION ---
           MOVE '--- DEDUCTIONS ---' TO SLIP-SEC-TITLE
           WRITE SLIP-LINE FROM SLIP-SECTION-HDR

           IF PAY-401K-DEDUCT > 0
               MOVE '401(K) CONTRIBUTION' TO SLIP-DED-DESC
               MOVE PAY-401K-DEDUCT TO WS-EDIT-AMT
               MOVE WS-EDIT-AMT TO SLIP-DED-AMT
               WRITE SLIP-LINE FROM SLIP-DEDUCT-LINE
           END-IF

           IF PAY-HEALTH-DEDUCT > 0
               MOVE 'HEALTH INSURANCE' TO SLIP-DED-DESC
               MOVE PAY-HEALTH-DEDUCT TO WS-EDIT-AMT
               MOVE WS-EDIT-AMT TO SLIP-DED-AMT
               WRITE SLIP-LINE FROM SLIP-DEDUCT-LINE
           END-IF

           IF PAY-DENTAL-DEDUCT > 0
               MOVE 'DENTAL INSURANCE' TO SLIP-DED-DESC
               MOVE PAY-DENTAL-DEDUCT TO WS-EDIT-AMT
               MOVE WS-EDIT-AMT TO SLIP-DED-AMT
               WRITE SLIP-LINE FROM SLIP-DEDUCT-LINE
           END-IF

           IF PAY-VISION-DEDUCT > 0
               MOVE 'VISION INSURANCE' TO SLIP-DED-DESC
               MOVE PAY-VISION-DEDUCT TO WS-EDIT-AMT
               MOVE WS-EDIT-AMT TO SLIP-DED-AMT
               WRITE SLIP-LINE FROM SLIP-DEDUCT-LINE
           END-IF

           WRITE SLIP-LINE FROM SLIP-BLANK-LINE

      * --- TOTALS ---
           MOVE '--- SUMMARY ---' TO SLIP-SEC-TITLE
           WRITE SLIP-LINE FROM SLIP-SECTION-HDR

           MOVE 'GROSS PAY' TO SLIP-TOT-DESC
           MOVE PAY-GROSS-PAY TO SLIP-TOT-CURRENT
           MOVE PAY-YTD-GROSS TO SLIP-TOT-YTD
           WRITE SLIP-LINE FROM SLIP-TOTAL-LINE

           MOVE 'TOTAL TAXES' TO SLIP-TOT-DESC
           MOVE PAY-TOTAL-TAX TO SLIP-TOT-CURRENT
           MOVE ZEROS TO SLIP-TOT-YTD
           WRITE SLIP-LINE FROM SLIP-TOTAL-LINE

           MOVE 'TOTAL DEDUCTIONS' TO SLIP-TOT-DESC
           MOVE PAY-TOTAL-DEDUCT TO SLIP-TOT-CURRENT
           MOVE ZEROS TO SLIP-TOT-YTD
           WRITE SLIP-LINE FROM SLIP-TOTAL-LINE

           WRITE SLIP-LINE FROM SLIP-SEPARATOR

           MOVE '*** NET PAY ***' TO SLIP-TOT-DESC
           MOVE PAY-NET-PAY TO SLIP-TOT-CURRENT
           MOVE PAY-YTD-NET TO SLIP-TOT-YTD
           WRITE SLIP-LINE FROM SLIP-TOTAL-LINE

           WRITE SLIP-LINE FROM SLIP-SEPARATOR

      * Direct deposit information
           IF PAY-IS-DD
               MOVE 'YES' TO SLIP-DD-FLAG
               MOVE PAY-BANK-ROUTING TO SLIP-DD-ROUTING
      * Mask account number for security
               STRING '***********'
                      PAY-BANK-ACCOUNT(12:6)
                   DELIMITED BY SIZE INTO SLIP-DD-ACCT
               END-STRING
           ELSE
               MOVE 'NO'  TO SLIP-DD-FLAG
               MOVE SPACES TO SLIP-DD-ROUTING
               MOVE SPACES TO SLIP-DD-ACCT
           END-IF
           WRITE SLIP-LINE FROM SLIP-DD-LINE

           WRITE SLIP-LINE FROM SLIP-BLANK-LINE
           WRITE SLIP-LINE FROM SLIP-SEPARATOR
           .

      ******************************************************************
      * 3000 - FINALIZE
      ******************************************************************
       3000-FINALIZE.

           CLOSE EMPFILE PAYFILE SLIPFILE PARMFILE

           DISPLAY 'PYPSLIP1 COMPLETED'
           DISPLAY '  RECORDS READ:    ' WS-RECORDS-READ
           DISPLAY '  SLIPS PRINTED:   ' WS-SLIPS-PRINTED
           DISPLAY '  RECORDS SKIPPED: ' WS-RECORDS-SKIP

           MOVE 0 TO RETURN-CODE
           .

      ******************************************************************
      * 8000 - FORMAT DATE FIELD
      ******************************************************************
       8000-FORMAT-DATE-FIELD.

           CONTINUE
           .
