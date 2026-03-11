       IDENTIFICATION DIVISION.
       PROGRAM-ID. PYCALC01.
      ******************************************************************
      * PYCALC01 - PAYROLL CALCULATION PROGRAM
      *
      * BATCH PROGRAM - Run via JCL
      *
      * FUNCTION: Calculates gross pay, taxes, deductions, and net
      *           pay for all employees with pending payroll records.
      *           Uses employee master for compensation/deduction info.
      *           Applies federal and state tax tables.
      *
      * FILES:    EMPFILE  - Employee Master VSAM KSDS (Input)
      *           PAYFILE  - Payroll Current VSAM KSDS (I-O)
      *           RPTFILE  - Calculation Summary Report (Output)
      *           PARMFILE - Parameters (pay period, check date)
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

       FD  PAYFILE.
           COPY PAYRECRD.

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
           05  WS-PAY-STATUS       PIC X(02).
           05  WS-RPT-STATUS       PIC X(02).
           05  WS-PARM-STATUS      PIC X(02).

       01  WS-FLAGS.
           05  WS-EOF-FLAG         PIC X(01) VALUE 'N'.
               88  END-OF-FILE     VALUE 'Y'.
               88  NOT-END-OF-FILE VALUE 'N'.

       01  WS-PARM-DATA.
           05  WS-PARM-KEYWORD     PIC X(08).
           05  FILLER              PIC X(01).
           05  WS-PARM-VALUE       PIC X(71).

       01  WS-PAY-PERIOD-END       PIC X(08) VALUE SPACES.
       01  WS-CHECK-DATE           PIC X(08) VALUE SPACES.
       01  WS-CHECK-SEQ            PIC 9(08) VALUE 10000000.

       01  WS-COUNTERS.
           05  WS-RECORDS-READ     PIC 9(06) VALUE ZEROS.
           05  WS-RECORDS-CALC     PIC 9(06) VALUE ZEROS.
           05  WS-RECORDS-SKIP     PIC 9(06) VALUE ZEROS.
           05  WS-RECORDS-ERROR    PIC 9(06) VALUE ZEROS.
           05  WS-LINE-COUNT       PIC 9(02) VALUE 99.
           05  WS-PAGE-NUM         PIC 9(04) VALUE ZEROS.

       01  WS-DATE-FIELDS.
           05  WS-CURRENT-DATE     PIC X(08).
           05  WS-DISPLAY-DATE     PIC X(10).

      ******************************************************************
      * TAX CALCULATION WORK FIELDS
      ******************************************************************
       01  WS-CALC-FIELDS.
           05  WS-GROSS-PAY        PIC S9(09)V99 VALUE ZEROS.
           05  WS-REG-PAY          PIC S9(09)V99 VALUE ZEROS.
           05  WS-OT-PAY           PIC S9(09)V99 VALUE ZEROS.
           05  WS-HOL-PAY          PIC S9(09)V99 VALUE ZEROS.
           05  WS-HOURLY-RATE      PIC S9(05)V99 VALUE ZEROS.
           05  WS-OT-RATE          PIC S9(05)V99 VALUE ZEROS.
           05  WS-PERIOD-SALARY    PIC S9(09)V99 VALUE ZEROS.
           05  WS-ANNUAL-EQUIV     PIC S9(09)V99 VALUE ZEROS.

      * Federal tax brackets (simplified 2024)
       01  WS-FED-TAX-FIELDS.
           05  WS-FED-TAXABLE      PIC S9(09)V99 VALUE ZEROS.
           05  WS-FED-TAX-AMT      PIC S9(07)V99 VALUE ZEROS.
           05  WS-FED-EXEMPTION    PIC S9(07)V99 VALUE ZEROS.
           05  WS-FED-EXEMPT-AMT   PIC S9(07)V99 VALUE 4300.00.

      * State tax (simplified - flat percentage)
       01  WS-STATE-TAX-FIELDS.
           05  WS-STATE-TAXABLE    PIC S9(09)V99 VALUE ZEROS.
           05  WS-STATE-TAX-AMT    PIC S9(07)V99 VALUE ZEROS.
           05  WS-STATE-TAX-RATE   PIC S9(01)V9999 VALUE 0.0500.

      * FICA fields
       01  WS-FICA-FIELDS.
           05  WS-FICA-SS-AMT      PIC S9(07)V99 VALUE ZEROS.
           05  WS-FICA-MED-AMT     PIC S9(07)V99 VALUE ZEROS.
           05  WS-FICA-SS-RATE     PIC S9(01)V9999 VALUE 0.0620.
           05  WS-FICA-MED-RATE    PIC S9(01)V9999 VALUE 0.0145.
           05  WS-FICA-SS-LIMIT    PIC S9(09)V99 VALUE 168600.00.
           05  WS-FICA-SS-YTD      PIC S9(09)V99 VALUE ZEROS.

      * Deduction amounts per pay period
       01  WS-DEDUCTION-FIELDS.
           05  WS-401K-AMT         PIC S9(07)V99 VALUE ZEROS.
           05  WS-HEALTH-AMT       PIC S9(07)V99 VALUE ZEROS.
           05  WS-DENTAL-AMT       PIC S9(07)V99 VALUE ZEROS.
           05  WS-VISION-AMT       PIC S9(07)V99 VALUE ZEROS.
           05  WS-TOTAL-DEDUCT     PIC S9(07)V99 VALUE ZEROS.
           05  WS-TOTAL-TAX        PIC S9(07)V99 VALUE ZEROS.
           05  WS-NET-PAY          PIC S9(09)V99 VALUE ZEROS.

      * Health plan premiums per pay period (biweekly)
       01  WS-HEALTH-PREMIUMS.
           05  WS-SINGLE-HEALTH    PIC S9(05)V99 VALUE 125.00.
           05  WS-FAMILY-HEALTH    PIC S9(05)V99 VALUE 350.00.
           05  WS-DENTAL-PREMIUM   PIC S9(05)V99 VALUE 25.00.
           05  WS-VISION-PREMIUM   PIC S9(05)V99 VALUE 15.00.

      * Grand totals for report
       01  WS-GRAND-TOTALS.
           05  WS-GT-GROSS         PIC S9(13)V99 VALUE ZEROS.
           05  WS-GT-FED-TAX       PIC S9(11)V99 VALUE ZEROS.
           05  WS-GT-STATE-TAX     PIC S9(11)V99 VALUE ZEROS.
           05  WS-GT-FICA          PIC S9(11)V99 VALUE ZEROS.
           05  WS-GT-DEDUCTIONS    PIC S9(11)V99 VALUE ZEROS.
           05  WS-GT-NET           PIC S9(13)V99 VALUE ZEROS.

      * Report lines
       01  RPT-HEADER.
           05  FILLER              PIC X(01) VALUE '1'.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(50)
               VALUE 'PYCALC01 - PAYROLL CALCULATION SUMMARY'.
           05  FILLER              PIC X(30) VALUE SPACES.
           05  FILLER              PIC X(06) VALUE 'DATE: '.
           05  RPT-H-DATE          PIC X(08).
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(06) VALUE 'PAGE: '.
           05  RPT-H-PAGE          PIC Z,ZZ9.
           05  FILLER              PIC X(17) VALUE SPACES.

       01  RPT-SUBHDR.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(05) VALUE SPACES.
           05  FILLER              PIC X(12) VALUE 'PAY PERIOD: '.
           05  RPT-SH-PERIOD       PIC X(08).
           05  FILLER              PIC X(10) VALUE SPACES.
           05  FILLER              PIC X(12) VALUE 'CHECK DATE: '.
           05  RPT-SH-CHKDTE       PIC X(08).
           05  FILLER              PIC X(77) VALUE SPACES.

       01  RPT-COL-HDR.
           05  FILLER              PIC X(01) VALUE ' '.
           05  FILLER              PIC X(06) VALUE 'EMP-ID'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(20) VALUE 'EMPLOYEE NAME'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(11) VALUE '  GROSS PAY'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(10) VALUE '   FED TAX'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(10) VALUE ' STATE TAX'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(10) VALUE '      FICA'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(10) VALUE '   DEDUCTS'.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  FILLER              PIC X(11) VALUE '    NET PAY'.
           05  FILLER              PIC X(37) VALUE SPACES.

       01  RPT-DETAIL.
           05  FILLER              PIC X(01) VALUE ' '.
           05  RPT-DT-EMPID        PIC X(06).
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-NAME         PIC X(20).
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-GROSS        PIC $$$,$$$,$$9.99.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-FED          PIC $$$$,$$9.99.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-STATE        PIC $$$$,$$9.99.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-FICA         PIC $$$$,$$9.99.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-DEDUCT       PIC $$$$,$$9.99.
           05  FILLER              PIC X(01) VALUE SPACES.
           05  RPT-DT-NET          PIC $$$,$$$,$$9.99.
           05  FILLER              PIC X(23) VALUE SPACES.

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
                       PARMFILE
                I-O    PAYFILE
                OUTPUT RPTFILE

           IF WS-PAY-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING PAYROLL FILE: ' WS-PAY-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF

      * Read parameters
           PERFORM UNTIL WS-PARM-STATUS NOT = '00'
               READ PARMFILE INTO WS-PARM-DATA
                   AT END
                       EXIT PERFORM
                   NOT AT END
                       EVALUATE WS-PARM-KEYWORD
                           WHEN 'PERIOD  '
                               MOVE WS-PARM-VALUE(1:8)
                                   TO WS-PAY-PERIOD-END
                           WHEN 'CHKDATE '
                               MOVE WS-PARM-VALUE(1:8)
                                   TO WS-CHECK-DATE
                           WHEN 'CHKSEQ  '
                               COMPUTE WS-CHECK-SEQ =
                                   FUNCTION NUMVAL(
                                   WS-PARM-VALUE(1:8))
                       END-EVALUATE
               END-READ
           END-PERFORM

           IF WS-PAY-PERIOD-END = SPACES
               DISPLAY 'ERROR: PAY PERIOD NOT SPECIFIED'
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF

           DISPLAY 'PYCALC01 STARTING'
           DISPLAY '  PAY PERIOD END: ' WS-PAY-PERIOD-END
           DISPLAY '  CHECK DATE:     ' WS-CHECK-DATE
           .

      ******************************************************************
      * 2000 - PROCESS PAYROLL RECORDS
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

      * Only process pending records for the target period
           IF NOT PAY-PENDING
               ADD 1 TO WS-RECORDS-SKIP
               GO TO 2100-EXIT
           END-IF

           IF PAY-PERIOD-END NOT = WS-PAY-PERIOD-END
               ADD 1 TO WS-RECORDS-SKIP
               GO TO 2100-EXIT
           END-IF

      * Get employee master record
           MOVE PAY-EMP-ID TO EMP-ID

           READ EMPFILE
               KEY IS EMP-ID

           IF WS-EMP-STATUS NOT = '00'
               DISPLAY 'EMPLOYEE NOT FOUND: ' PAY-EMP-ID
               ADD 1 TO WS-RECORDS-ERROR
               GO TO 2100-EXIT
           END-IF

      * Calculate pay components
           PERFORM 4000-CALCULATE-GROSS-PAY
           PERFORM 4100-CALCULATE-FEDERAL-TAX
           PERFORM 4200-CALCULATE-STATE-TAX
           PERFORM 4300-CALCULATE-FICA
           PERFORM 4400-CALCULATE-DEDUCTIONS
           PERFORM 4500-CALCULATE-NET-PAY

      * Update payroll record
           PERFORM 5000-UPDATE-PAYROLL-RECORD

      * Print detail line
           IF WS-LINE-COUNT >= 55
               PERFORM 8000-PRINT-HEADERS
           END-IF
           PERFORM 5100-PRINT-DETAIL

           ADD 1 TO WS-RECORDS-CALC
           .

       2100-EXIT.
           EXIT.

      ******************************************************************
      * 4000 - CALCULATE GROSS PAY
      ******************************************************************
       4000-CALCULATE-GROSS-PAY.

           INITIALIZE WS-CALC-FIELDS

           IF EMP-SALARIED
      * Salaried employee: period salary based on frequency
               EVALUATE TRUE
                   WHEN EMP-WEEKLY
                       COMPUTE WS-PERIOD-SALARY =
                           EMP-ANNUAL-SALARY / 52
                   WHEN EMP-BIWEEKLY
                       COMPUTE WS-PERIOD-SALARY =
                           EMP-ANNUAL-SALARY / 26
                   WHEN EMP-MONTHLY
                       COMPUTE WS-PERIOD-SALARY =
                           EMP-ANNUAL-SALARY / 12
               END-EVALUATE
               MOVE WS-PERIOD-SALARY TO WS-REG-PAY
               MOVE WS-PERIOD-SALARY TO WS-GROSS-PAY
           ELSE
      * Hourly employee
               MOVE EMP-HOURLY-RATE TO WS-HOURLY-RATE
               COMPUTE WS-OT-RATE = WS-HOURLY-RATE * 1.5

               COMPUTE WS-REG-PAY =
                   PAY-REG-HOURS * WS-HOURLY-RATE
               COMPUTE WS-OT-PAY =
                   PAY-OT-HOURS * WS-OT-RATE
               COMPUTE WS-HOL-PAY =
                   PAY-HOLIDAY-HOURS * WS-HOURLY-RATE * 2

               COMPUTE WS-GROSS-PAY =
                   WS-REG-PAY + WS-OT-PAY + WS-HOL-PAY
           END-IF

      * Annualize for tax calculation
           EVALUATE TRUE
               WHEN EMP-WEEKLY
                   COMPUTE WS-ANNUAL-EQUIV = WS-GROSS-PAY * 52
               WHEN EMP-BIWEEKLY
                   COMPUTE WS-ANNUAL-EQUIV = WS-GROSS-PAY * 26
               WHEN EMP-MONTHLY
                   COMPUTE WS-ANNUAL-EQUIV = WS-GROSS-PAY * 12
           END-EVALUATE
           .

      ******************************************************************
      * 4100 - CALCULATE FEDERAL TAX (SIMPLIFIED BRACKETS)
      ******************************************************************
       4100-CALCULATE-FEDERAL-TAX.

      * Calculate exemption amount
           COMPUTE WS-FED-EXEMPTION =
               EMP-FED-EXEMPTIONS * WS-FED-EXEMPT-AMT

      * Taxable income (annualized)
           COMPUTE WS-FED-TAXABLE =
               WS-ANNUAL-EQUIV - WS-FED-EXEMPTION

           IF WS-FED-TAXABLE < 0
               MOVE ZEROS TO WS-FED-TAXABLE
           END-IF

      * Simplified progressive federal tax brackets (2024)
           EVALUATE TRUE
               WHEN WS-FED-TAXABLE <= 11600
                   COMPUTE WS-FED-TAX-AMT =
                       WS-FED-TAXABLE * 0.10
               WHEN WS-FED-TAXABLE <= 47150
                   COMPUTE WS-FED-TAX-AMT =
                       1160 + ((WS-FED-TAXABLE - 11600) * 0.12)
               WHEN WS-FED-TAXABLE <= 100525
                   COMPUTE WS-FED-TAX-AMT =
                       5426 + ((WS-FED-TAXABLE - 47150) * 0.22)
               WHEN WS-FED-TAXABLE <= 191950
                   COMPUTE WS-FED-TAX-AMT =
                       17168.50 +
                       ((WS-FED-TAXABLE - 100525) * 0.24)
               WHEN WS-FED-TAXABLE <= 243725
                   COMPUTE WS-FED-TAX-AMT =
                       39110.50 +
                       ((WS-FED-TAXABLE - 191950) * 0.32)
               WHEN WS-FED-TAXABLE <= 609350
                   COMPUTE WS-FED-TAX-AMT =
                       55678.50 +
                       ((WS-FED-TAXABLE - 243725) * 0.35)
               WHEN OTHER
                   COMPUTE WS-FED-TAX-AMT =
                       183647.25 +
                       ((WS-FED-TAXABLE - 609350) * 0.37)
           END-EVALUATE

      * De-annualize to per-period amount
           EVALUATE TRUE
               WHEN EMP-WEEKLY
                   COMPUTE WS-FED-TAX-AMT =
                       WS-FED-TAX-AMT / 52
               WHEN EMP-BIWEEKLY
                   COMPUTE WS-FED-TAX-AMT =
                       WS-FED-TAX-AMT / 26
               WHEN EMP-MONTHLY
                   COMPUTE WS-FED-TAX-AMT =
                       WS-FED-TAX-AMT / 12
           END-EVALUATE
           .

      ******************************************************************
      * 4200 - CALCULATE STATE TAX (FLAT RATE)
      ******************************************************************
       4200-CALCULATE-STATE-TAX.

           COMPUTE WS-STATE-TAX-AMT =
               WS-GROSS-PAY * WS-STATE-TAX-RATE
           .

      ******************************************************************
      * 4300 - CALCULATE FICA (SS + MEDICARE)
      ******************************************************************
       4300-CALCULATE-FICA.

      * Social Security - check YTD cap
           MOVE PAY-YTD-FICA-SS TO WS-FICA-SS-YTD

           IF WS-FICA-SS-YTD >= WS-FICA-SS-LIMIT
               MOVE ZEROS TO WS-FICA-SS-AMT
           ELSE
               COMPUTE WS-FICA-SS-AMT =
                   WS-GROSS-PAY * WS-FICA-SS-RATE

      * Check if this pushes over the limit
               IF (WS-FICA-SS-YTD + WS-FICA-SS-AMT)
                   > WS-FICA-SS-LIMIT
                   COMPUTE WS-FICA-SS-AMT =
                       WS-FICA-SS-LIMIT - WS-FICA-SS-YTD
               END-IF
           END-IF

      * Medicare - no cap
           COMPUTE WS-FICA-MED-AMT =
               WS-GROSS-PAY * WS-FICA-MED-RATE
           .

      ******************************************************************
      * 4400 - CALCULATE VOLUNTARY DEDUCTIONS
      ******************************************************************
       4400-CALCULATE-DEDUCTIONS.

      * 401K contribution
           COMPUTE WS-401K-AMT =
               WS-GROSS-PAY * (EMP-401K-PCT / 100)

      * Health insurance premium
           EVALUATE TRUE
               WHEN EMP-NO-HEALTH
                   MOVE ZEROS TO WS-HEALTH-AMT
               WHEN EMP-SINGLE-PLAN
                   MOVE WS-SINGLE-HEALTH TO WS-HEALTH-AMT
               WHEN EMP-FAMILY-PLAN
                   MOVE WS-FAMILY-HEALTH TO WS-HEALTH-AMT
           END-EVALUATE

      * Dental
           IF EMP-HAS-DENTAL
               MOVE WS-DENTAL-PREMIUM TO WS-DENTAL-AMT
           ELSE
               MOVE ZEROS TO WS-DENTAL-AMT
           END-IF

      * Vision
           IF EMP-HAS-VISION
               MOVE WS-VISION-PREMIUM TO WS-VISION-AMT
           ELSE
               MOVE ZEROS TO WS-VISION-AMT
           END-IF

           COMPUTE WS-TOTAL-DEDUCT =
               WS-401K-AMT + WS-HEALTH-AMT +
               WS-DENTAL-AMT + WS-VISION-AMT
           .

      ******************************************************************
      * 4500 - CALCULATE NET PAY
      ******************************************************************
       4500-CALCULATE-NET-PAY.

           COMPUTE WS-TOTAL-TAX =
               WS-FED-TAX-AMT + WS-STATE-TAX-AMT +
               WS-FICA-SS-AMT + WS-FICA-MED-AMT

           COMPUTE WS-NET-PAY =
               WS-GROSS-PAY - WS-TOTAL-TAX - WS-TOTAL-DEDUCT

      * Accumulate grand totals
           ADD WS-GROSS-PAY     TO WS-GT-GROSS
           ADD WS-FED-TAX-AMT   TO WS-GT-FED-TAX
           ADD WS-STATE-TAX-AMT TO WS-GT-STATE-TAX
           ADD WS-FICA-SS-AMT   TO WS-GT-FICA
           ADD WS-FICA-MED-AMT  TO WS-GT-FICA
           ADD WS-TOTAL-DEDUCT  TO WS-GT-DEDUCTIONS
           ADD WS-NET-PAY       TO WS-GT-NET
           .

      ******************************************************************
      * 5000 - UPDATE PAYROLL RECORD WITH CALCULATED VALUES
      ******************************************************************
       5000-UPDATE-PAYROLL-RECORD.

           MOVE WS-GROSS-PAY       TO PAY-GROSS-PAY
           MOVE WS-REG-PAY         TO PAY-REG-PAY
           MOVE WS-OT-PAY          TO PAY-OT-PAY
           MOVE WS-HOL-PAY         TO PAY-HOLIDAY-PAY

           MOVE WS-FED-TAX-AMT     TO PAY-FED-TAX
           MOVE WS-STATE-TAX-AMT   TO PAY-STATE-TAX
           MOVE ZEROS              TO PAY-LOCAL-TAX
           MOVE WS-FICA-SS-AMT     TO PAY-FICA-SS
           MOVE WS-FICA-MED-AMT    TO PAY-FICA-MED
           MOVE WS-TOTAL-TAX       TO PAY-TOTAL-TAX

           MOVE WS-401K-AMT        TO PAY-401K-DEDUCT
           MOVE WS-HEALTH-AMT      TO PAY-HEALTH-DEDUCT
           MOVE WS-DENTAL-AMT      TO PAY-DENTAL-DEDUCT
           MOVE WS-VISION-AMT      TO PAY-VISION-DEDUCT
           MOVE ZEROS              TO PAY-LIFE-INS-DEDUCT
           MOVE ZEROS              TO PAY-OTHER-DEDUCT
           MOVE WS-TOTAL-DEDUCT    TO PAY-TOTAL-DEDUCT

           MOVE WS-NET-PAY         TO PAY-NET-PAY

      * Assign check number and date
           ADD 1 TO WS-CHECK-SEQ
           MOVE WS-CHECK-SEQ       TO PAY-CHECK-NUMBER
           MOVE WS-CHECK-DATE      TO PAY-CHECK-DATE

      * Update YTD fields
           ADD WS-GROSS-PAY     TO PAY-YTD-GROSS
           ADD WS-FED-TAX-AMT   TO PAY-YTD-FED-TAX
           ADD WS-STATE-TAX-AMT TO PAY-YTD-STATE-TAX
           ADD WS-FICA-SS-AMT   TO PAY-YTD-FICA-SS
           ADD WS-FICA-MED-AMT  TO PAY-YTD-FICA-MED
           ADD WS-401K-AMT      TO PAY-YTD-401K
           ADD WS-NET-PAY       TO PAY-YTD-NET

      * Set status to calculated
           SET PAY-CALCULATED TO TRUE

           REWRITE PAYROLL-RECORD

           IF WS-PAY-STATUS NOT = '00'
               DISPLAY 'REWRITE ERROR FOR: ' PAY-EMP-ID
                       ' STATUS: ' WS-PAY-STATUS
               ADD 1 TO WS-RECORDS-ERROR
           END-IF
           .

      ******************************************************************
      * 5100 - PRINT DETAIL LINE
      ******************************************************************
       5100-PRINT-DETAIL.

           MOVE PAY-EMP-ID TO RPT-DT-EMPID

           STRING EMP-LAST-NAME DELIMITED BY SPACES
                  ', ' DELIMITED BY SIZE
                  EMP-FIRST-NAME DELIMITED BY SPACES
               INTO RPT-DT-NAME
           END-STRING

           MOVE WS-GROSS-PAY     TO RPT-DT-GROSS
           MOVE WS-FED-TAX-AMT   TO RPT-DT-FED
           MOVE WS-STATE-TAX-AMT TO RPT-DT-STATE
           COMPUTE RPT-DT-FICA =
               WS-FICA-SS-AMT + WS-FICA-MED-AMT
           MOVE WS-TOTAL-DEDUCT  TO RPT-DT-DEDUCT
           MOVE WS-NET-PAY       TO RPT-DT-NET

           WRITE REPORT-LINE FROM RPT-DETAIL
           ADD 1 TO WS-LINE-COUNT
           .

      ******************************************************************
      * 3000 - FINALIZE
      ******************************************************************
       3000-FINALIZE.

           CLOSE EMPFILE PAYFILE RPTFILE PARMFILE

           DISPLAY 'PYCALC01 COMPLETED'
           DISPLAY '  RECORDS READ:       ' WS-RECORDS-READ
           DISPLAY '  RECORDS CALCULATED: ' WS-RECORDS-CALC
           DISPLAY '  RECORDS SKIPPED:    ' WS-RECORDS-SKIP
           DISPLAY '  RECORDS ERROR:      ' WS-RECORDS-ERROR
           DISPLAY '  TOTAL GROSS PAY:    ' WS-GT-GROSS
           DISPLAY '  TOTAL NET PAY:      ' WS-GT-NET

           IF WS-RECORDS-ERROR > 0
               MOVE 4 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF
           .

      ******************************************************************
      * 8000 - PRINT HEADERS
      ******************************************************************
       8000-PRINT-HEADERS.

           ADD 1 TO WS-PAGE-NUM
           MOVE WS-CURRENT-DATE TO RPT-H-DATE
           MOVE WS-PAGE-NUM     TO RPT-H-PAGE

           WRITE REPORT-LINE FROM RPT-HEADER
               AFTER ADVANCING PAGE

           MOVE WS-PAY-PERIOD-END TO RPT-SH-PERIOD
           MOVE WS-CHECK-DATE     TO RPT-SH-CHKDTE
           WRITE REPORT-LINE FROM RPT-SUBHDR

           MOVE SPACES TO REPORT-LINE
           WRITE REPORT-LINE
           WRITE REPORT-LINE FROM RPT-COL-HDR
           MOVE SPACES TO REPORT-LINE
           WRITE REPORT-LINE
           MOVE 6 TO WS-LINE-COUNT
           .
