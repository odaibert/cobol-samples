       IDENTIFICATION DIVISION.
       PROGRAM-ID. PYENT000.
      ******************************************************************
      * PYENT000 - PAYROLL TIME ENTRY PROGRAM
      *
      * CICS ONLINE TRANSACTION: PTIM
      *
      * FUNCTION: Allows payroll clerks to enter hours worked for
      *           employees. Creates/updates payroll records in
      *           the Payroll Current VSAM file.
      *
      * FILES:    PAYFILE  - Payroll Current VSAM KSDS
      *           EMPFILE  - Employee Master VSAM KSDS
      *
      * TRANS:    PTIM     - Payroll Time Entry transaction
      *
      * DATE:     2024-01-15
      * AUTHOR:   PAYROLL SYSTEMS TEAM
      ******************************************************************
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.

       01  WS-PROGRAM-FIELDS.
           05  WS-RESP             PIC S9(08) COMP.
           05  WS-COMMAREA-LEN    PIC S9(04) COMP VALUE +120.
           05  WS-TRANS-ID         PIC X(04) VALUE 'PTIM'.

       01  WS-FLAGS.
           05  WS-VALID-FLAG       PIC X(01) VALUE 'Y'.
               88  DATA-IS-VALID   VALUE 'Y'.
               88  DATA-NOT-VALID  VALUE 'N'.
           05  WS-NEW-RECORD       PIC X(01) VALUE 'N'.
               88  IS-NEW-RECORD   VALUE 'Y'.
               88  IS-EXISTING     VALUE 'N'.

       01  WS-DATE-FIELDS.
           05  WS-CURRENT-DATE     PIC X(08).
           05  WS-ABSTIME          PIC S9(15) COMP-3.

       01  WS-WORK-FIELDS.
           05  WS-TOTAL-HOURS      PIC S9(03)V99 COMP-3.
           05  WS-PAY-KEY          PIC X(14).
           05  WS-EDIT-HOURS       PIC ZZ9.99.
           05  WS-INPUT-HOURS      PIC S9(03)V99.

       01  WS-MESSAGE              PIC X(70) VALUE SPACES.

      * Communication area
       01  WS-COMMAREA.
           05  CA-EMP-ID           PIC X(06).
           05  CA-PAY-PERIOD       PIC X(08).
           05  CA-STATE            PIC X(01).
               88  CA-INITIAL      VALUE 'I'.
               88  CA-ENTRY        VALUE 'E'.
               88  CA-CONFIRM      VALUE 'C'.
           05  CA-USERID           PIC X(08).
           05  FILLER              PIC X(97).

      * Employee record
           COPY EMPRECRD.

      * Payroll record
           COPY PAYRECRD.

      * Error messages
           COPY ERRMSG.

       LINKAGE SECTION.
       01  DFHCOMMAREA             PIC X(120).

       PROCEDURE DIVISION.
      ******************************************************************
      * MAIN CONTROL
      ******************************************************************
       0000-MAIN-CONTROL.

           IF EIBCALEN = 0
               PERFORM 1000-FIRST-TIME
           ELSE
               MOVE DFHCOMMAREA TO WS-COMMAREA
               PERFORM 2000-PROCESS-INPUT
           END-IF

           EXEC CICS RETURN
               TRANSID(WS-TRANS-ID)
               COMMAREA(WS-COMMAREA)
               LENGTH(WS-COMMAREA-LEN)
           END-EXEC
           .

      ******************************************************************
      * 1000 - FIRST TIME SETUP
      ******************************************************************
       1000-FIRST-TIME.

           EXEC CICS ASSIGN
               USERID(CA-USERID)
           END-EXEC

           EXEC CICS SEND TEXT
               FROM(WS-MESSAGE)
               LENGTH(70)
               ERASE
           END-EXEC

           INITIALIZE WS-COMMAREA
           SET CA-INITIAL TO TRUE
           MOVE 'TIME ENTRY: ENTER EMP-ID(6) PERIOD(8) ON CMD LINE'
               TO WS-MESSAGE

           EXEC CICS SEND TEXT
               FROM(WS-MESSAGE)
               LENGTH(70)
               ERASE
           END-EXEC
           .

      ******************************************************************
      * 2000 - PROCESS INPUT
      ******************************************************************
       2000-PROCESS-INPUT.

           EVALUATE EIBAID
               WHEN DFHPF3
                   EXEC CICS SEND CONTROL ERASE FREEKB END-EXEC
                   EXEC CICS RETURN END-EXEC
               WHEN DFHENTER
                   PERFORM 3000-PROCESS-ENTRY
               WHEN OTHER
                   MOVE 'INVALID KEY' TO WS-MESSAGE
                   EXEC CICS SEND TEXT
                       FROM(WS-MESSAGE) LENGTH(70)
                   END-EXEC
           END-EVALUATE
           .

      ******************************************************************
      * 3000 - PROCESS TIME ENTRY
      ******************************************************************
       3000-PROCESS-ENTRY.

           EVALUATE TRUE
               WHEN CA-INITIAL
                   PERFORM 3100-SETUP-TIME-ENTRY
               WHEN CA-ENTRY
                   PERFORM 3200-SAVE-TIME-ENTRY
               WHEN CA-CONFIRM
                   PERFORM 3300-CONFIRM-ENTRY
           END-EVALUATE
           .

      ******************************************************************
      * 3100 - SETUP: VALIDATE EMP AND PERIOD
      ******************************************************************
       3100-SETUP-TIME-ENTRY.

           EXEC CICS RECEIVE
               INTO(WS-COMMAREA)
               LENGTH(WS-COMMAREA-LEN)
               RESP(WS-RESP)
           END-EXEC

           IF CA-EMP-ID = SPACES
               MOVE 'ENTER EMPLOYEE ID' TO WS-MESSAGE
               EXEC CICS SEND TEXT
                   FROM(WS-MESSAGE) LENGTH(70)
               END-EXEC
               GO TO 3100-EXIT
           END-IF

      * Validate employee exists
           MOVE CA-EMP-ID TO EMP-ID

           EXEC CICS READ
               FILE('EMPFILE')
               INTO(EMPLOYEE-RECORD)
               RIDFLD(EMP-ID)
               KEYLENGTH(6)
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE 'EMPLOYEE NOT FOUND' TO WS-MESSAGE
               EXEC CICS SEND TEXT
                   FROM(WS-MESSAGE) LENGTH(70)
               END-EXEC
               GO TO 3100-EXIT
           END-IF

      * Check if payroll record already exists
           STRING CA-EMP-ID CA-PAY-PERIOD
               DELIMITED BY SIZE INTO WS-PAY-KEY
           END-STRING

           EXEC CICS READ
               FILE('PAYFILE')
               INTO(PAYROLL-RECORD)
               RIDFLD(WS-PAY-KEY)
               KEYLENGTH(14)
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP = DFHRESP(NORMAL)
               SET IS-EXISTING TO TRUE
               MOVE 'EXISTING RECORD FOUND - ENTER UPDATED HOURS'
                   TO WS-MESSAGE
           ELSE
               SET IS-NEW-RECORD TO TRUE
               INITIALIZE PAYROLL-RECORD
               MOVE CA-EMP-ID     TO PAY-EMP-ID
               MOVE CA-PAY-PERIOD TO PAY-PERIOD-END
               SET PAY-PENDING    TO TRUE
               MOVE 'NEW RECORD - ENTER HOURS WORKED'
                   TO WS-MESSAGE
           END-IF

           SET CA-ENTRY TO TRUE

           EXEC CICS SEND TEXT
               FROM(WS-MESSAGE) LENGTH(70)
           END-EXEC
           .

       3100-EXIT.
           EXIT.

      ******************************************************************
      * 3200 - SAVE TIME ENTRY DATA
      ******************************************************************
       3200-SAVE-TIME-ENTRY.

           SET DATA-IS-VALID TO TRUE

      * Validate total hours don't exceed reasonable limit
           COMPUTE WS-TOTAL-HOURS =
               PAY-REG-HOURS + PAY-OT-HOURS +
               PAY-HOLIDAY-HOURS + PAY-SICK-HOURS +
               PAY-VACATION-HOURS + PAY-PERSONAL-HOURS

           IF WS-TOTAL-HOURS > 168
               MOVE 'TOTAL HOURS EXCEED 168 (7 DAYS X 24)'
                   TO WS-MESSAGE
               SET DATA-NOT-VALID TO TRUE
           END-IF

           IF PAY-REG-HOURS < 0
               MOVE 'REGULAR HOURS CANNOT BE NEGATIVE'
                   TO WS-MESSAGE
               SET DATA-NOT-VALID TO TRUE
           END-IF

           IF NOT DATA-IS-VALID
               EXEC CICS SEND TEXT
                   FROM(WS-MESSAGE) LENGTH(70)
               END-EXEC
               GO TO 3200-EXIT
           END-IF

      * Set audit fields
           PERFORM 8000-GET-DATE-TIME
           MOVE WS-CURRENT-DATE TO PAY-CREATED-DATE
           MOVE CA-USERID       TO PAY-CREATED-BY

      * Write or rewrite
           IF IS-NEW-RECORD
               EXEC CICS WRITE
                   FILE('PAYFILE')
                   FROM(PAYROLL-RECORD)
                   RIDFLD(WS-PAY-KEY)
                   KEYLENGTH(14)
                   RESP(WS-RESP)
               END-EXEC
           ELSE
               EXEC CICS READ
                   FILE('PAYFILE')
                   INTO(PAYROLL-RECORD)
                   RIDFLD(WS-PAY-KEY)
                   KEYLENGTH(14)
                   UPDATE
                   RESP(WS-RESP)
               END-EXEC

               IF WS-RESP = DFHRESP(NORMAL)
                   EXEC CICS REWRITE
                       FILE('PAYFILE')
                       FROM(PAYROLL-RECORD)
                       RESP(WS-RESP)
                   END-EXEC
               END-IF
           END-IF

           IF WS-RESP = DFHRESP(NORMAL)
               MOVE 'TIME ENTRY SAVED SUCCESSFULLY'
                   TO WS-MESSAGE
               SET CA-INITIAL TO TRUE
           ELSE
               MOVE 'ERROR SAVING TIME ENTRY' TO WS-MESSAGE
           END-IF

           EXEC CICS SEND TEXT
               FROM(WS-MESSAGE) LENGTH(70)
           END-EXEC
           .

       3200-EXIT.
           EXIT.

      ******************************************************************
      * 3300 - CONFIRM ENTRY
      ******************************************************************
       3300-CONFIRM-ENTRY.

           MOVE 'ENTRY CONFIRMED' TO WS-MESSAGE
           SET CA-INITIAL TO TRUE

           EXEC CICS SEND TEXT
               FROM(WS-MESSAGE) LENGTH(70)
           END-EXEC
           .

      ******************************************************************
      * 8000 - GET DATE AND TIME
      ******************************************************************
       8000-GET-DATE-TIME.

           EXEC CICS ASKTIME
               ABSTIME(WS-ABSTIME)
           END-EXEC

           EXEC CICS FORMATTIME
               ABSTIME(WS-ABSTIME)
               YYYYMMDD(WS-CURRENT-DATE)
           END-EXEC
           .
