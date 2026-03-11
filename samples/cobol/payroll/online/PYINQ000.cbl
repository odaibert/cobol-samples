       IDENTIFICATION DIVISION.
       PROGRAM-ID. PYINQ000.
      ******************************************************************
      * PYINQ000 - PAYROLL INQUIRY PROGRAM
      *
      * CICS ONLINE TRANSACTION: PINQ
      * BMS MAP: PYINQMP / PYINQM1
      *
      * FUNCTION: Allows users to inquire on payroll records for a
      *           given employee and pay period. Supports navigation
      *           between pay periods using PF7/PF8.
      *
      * FILES:    PAYFILE  - Payroll Current VSAM KSDS
      *           EMPFILE  - Employee Master VSAM KSDS
      *
      * TRANS:    PINQ     - Payroll Inquiry transaction
      *
      * DATE:     2024-01-15
      * AUTHOR:   PAYROLL SYSTEMS TEAM
      ******************************************************************
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.

       01  WS-PROGRAM-FIELDS.
           05  WS-RESP             PIC S9(08) COMP.
           05  WS-RESP2            PIC S9(08) COMP.
           05  WS-COMMAREA-LEN    PIC S9(04) COMP VALUE +100.
           05  WS-MAP-NAME         PIC X(08) VALUE 'PYINQM1'.
           05  WS-MAPSET-NAME      PIC X(08) VALUE 'PYINQMP'.
           05  WS-TRANS-ID         PIC X(04) VALUE 'PINQ'.

       01  WS-FLAGS.
           05  WS-BROWSE-FLAG      PIC X(01) VALUE 'N'.
               88  BROWSE-ACTIVE   VALUE 'Y'.

       01  WS-DATE-FIELDS.
           05  WS-CURRENT-DATE     PIC X(08).
           05  WS-DISPLAY-DATE     PIC X(10).

       01  WS-EDIT-FIELDS.
           05  WS-EDIT-HOURS       PIC ZZ9.99.
           05  WS-EDIT-AMOUNT      PIC $$$,$$$,$$9.99.
           05  WS-EDIT-TAX         PIC $$$$,$$9.99.
           05  WS-EDIT-STATUS      PIC X(10).

       01  WS-MESSAGE              PIC X(70) VALUE SPACES.

       01  WS-PAY-KEY              PIC X(14).
       01  WS-BROWSE-KEY           PIC X(14).

      * Communication area
       01  WS-COMMAREA.
           05  CA-EMP-ID           PIC X(06).
           05  CA-PAY-PERIOD       PIC X(08).
           05  CA-STATE            PIC X(01).
               88  CA-INITIAL      VALUE 'I'.
               88  CA-INQUIRY      VALUE 'Q'.
           05  FILLER              PIC X(85).

      * Employee record
           COPY EMPRECRD.

      * Payroll record
           COPY PAYRECRD.

      * Error messages
           COPY ERRMSG.

      * BMS map I/O area
       01  PYINQM1I.
           COPY PYINQM1.
       01  PYINQM1O REDEFINES PYINQM1I.
           COPY PYINQM1.

       LINKAGE SECTION.
       01  DFHCOMMAREA             PIC X(100).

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
      * 1000 - FIRST TIME - SEND EMPTY MAP
      ******************************************************************
       1000-FIRST-TIME.

           INITIALIZE PYINQM1O
           MOVE FUNCTION CURRENT-DATE(1:8) TO WS-CURRENT-DATE
           MOVE WS-CURRENT-DATE TO DTEFLDO
           MOVE 'ENTER EMPLOYEE ID AND PAY PERIOD, PRESS ENTER'
               TO MSGO
           PERFORM 9000-SEND-MAP
           INITIALIZE WS-COMMAREA
           SET CA-INITIAL TO TRUE
           .

      ******************************************************************
      * 2000 - PROCESS INPUT
      ******************************************************************
       2000-PROCESS-INPUT.

           EVALUATE EIBAID
               WHEN DFHPF3
                   PERFORM 2100-EXIT-PROGRAM
               WHEN DFHPF7
                   PERFORM 2300-PREV-PERIOD
               WHEN DFHPF8
                   PERFORM 2400-NEXT-PERIOD
               WHEN DFHENTER
                   PERFORM 2500-INQUIRE-PAYROLL
               WHEN DFHCLEAR
                   PERFORM 1000-FIRST-TIME
               WHEN OTHER
                   MOVE 'INVALID KEY PRESSED' TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
           END-EVALUATE
           .

      ******************************************************************
      * 2100 - EXIT
      ******************************************************************
       2100-EXIT-PROGRAM.

           EXEC CICS SEND CONTROL
               ERASE FREEKB
           END-EXEC

           EXEC CICS RETURN
           END-EXEC
           .

      ******************************************************************
      * 2300 - BROWSE TO PREVIOUS PAY PERIOD
      ******************************************************************
       2300-PREV-PERIOD.

           IF CA-EMP-ID = SPACES
               MOVE 'ENTER AN EMPLOYEE ID FIRST' TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
               GO TO 2300-EXIT
           END-IF

           STRING CA-EMP-ID CA-PAY-PERIOD
               DELIMITED BY SIZE INTO WS-BROWSE-KEY
           END-STRING

           EXEC CICS STARTBR
               FILE('PAYFILE')
               RIDFLD(WS-BROWSE-KEY)
               KEYLENGTH(14)
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE 'CANNOT BROWSE PAYROLL RECORDS'
                   TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
               GO TO 2300-EXIT
           END-IF

           EXEC CICS READPREV
               FILE('PAYFILE')
               INTO(PAYROLL-RECORD)
               RIDFLD(WS-BROWSE-KEY)
               KEYLENGTH(14)
               RESP(WS-RESP)
           END-EXEC

           EXEC CICS ENDBR
               FILE('PAYFILE')
           END-EXEC

           IF WS-RESP = DFHRESP(NORMAL)
               IF PAY-EMP-ID = CA-EMP-ID
                   MOVE PAY-PERIOD-END TO CA-PAY-PERIOD
                   PERFORM 3000-GET-EMPLOYEE-NAME
                   PERFORM 5000-FORMAT-DISPLAY
                   MOVE 'PREVIOUS PAY PERIOD DISPLAYED'
                       TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
               ELSE
                   MOVE 'NO EARLIER PAY PERIOD FOUND'
                       TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
               END-IF
           ELSE
               MOVE 'BEGINNING OF PAYROLL RECORDS'
                   TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           END-IF
           .

       2300-EXIT.
           EXIT.

      ******************************************************************
      * 2400 - BROWSE TO NEXT PAY PERIOD
      ******************************************************************
       2400-NEXT-PERIOD.

           IF CA-EMP-ID = SPACES
               MOVE 'ENTER AN EMPLOYEE ID FIRST' TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
               GO TO 2400-EXIT
           END-IF

           STRING CA-EMP-ID CA-PAY-PERIOD
               DELIMITED BY SIZE INTO WS-BROWSE-KEY
           END-STRING

           EXEC CICS STARTBR
               FILE('PAYFILE')
               RIDFLD(WS-BROWSE-KEY)
               KEYLENGTH(14)
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE 'CANNOT BROWSE PAYROLL RECORDS'
                   TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
               GO TO 2400-EXIT
           END-IF

      * Skip current record
           EXEC CICS READNEXT
               FILE('PAYFILE')
               INTO(PAYROLL-RECORD)
               RIDFLD(WS-BROWSE-KEY)
               KEYLENGTH(14)
               RESP(WS-RESP)
           END-EXEC

      * Read next
           EXEC CICS READNEXT
               FILE('PAYFILE')
               INTO(PAYROLL-RECORD)
               RIDFLD(WS-BROWSE-KEY)
               KEYLENGTH(14)
               RESP(WS-RESP)
           END-EXEC

           EXEC CICS ENDBR
               FILE('PAYFILE')
           END-EXEC

           IF WS-RESP = DFHRESP(NORMAL)
               IF PAY-EMP-ID = CA-EMP-ID
                   MOVE PAY-PERIOD-END TO CA-PAY-PERIOD
                   PERFORM 3000-GET-EMPLOYEE-NAME
                   PERFORM 5000-FORMAT-DISPLAY
                   MOVE 'NEXT PAY PERIOD DISPLAYED'
                       TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
               ELSE
                   MOVE 'NO LATER PAY PERIOD FOUND'
                       TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
               END-IF
           ELSE
               MOVE 'END OF PAYROLL RECORDS' TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           END-IF
           .

       2400-EXIT.
           EXIT.

      ******************************************************************
      * 2500 - INQUIRE ON SPECIFIC PAYROLL RECORD
      ******************************************************************
       2500-INQUIRE-PAYROLL.

           PERFORM 9200-RECEIVE-MAP

           IF EMPIDL = 0
               MOVE 'ENTER AN EMPLOYEE ID' TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
               GO TO 2500-EXIT
           END-IF

           MOVE EMPIDI TO CA-EMP-ID

           IF PAYPERL > 0 AND PAYPERI NOT = 'YYYYMMDD'
               MOVE PAYPERI TO CA-PAY-PERIOD
           ELSE
      * Default to most recent pay period via browse
               PERFORM 2600-FIND-LATEST-PERIOD
               GO TO 2500-EXIT
           END-IF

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

           EVALUATE WS-RESP
               WHEN DFHRESP(NORMAL)
                   PERFORM 3000-GET-EMPLOYEE-NAME
                   PERFORM 5000-FORMAT-DISPLAY
                   SET CA-INQUIRY TO TRUE
                   MOVE 'PAYROLL RECORD FOUND' TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
               WHEN DFHRESP(NOTFND)
                   MOVE 'NO PAYROLL RECORD FOR THIS PERIOD'
                       TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
               WHEN OTHER
                   MOVE ERR-MSG-FILE-ERROR TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
           END-EVALUATE
           .

       2500-EXIT.
           EXIT.

      ******************************************************************
      * 2600 - FIND LATEST PAY PERIOD FOR EMPLOYEE
      ******************************************************************
       2600-FIND-LATEST-PERIOD.

      * Build a high key to start browsing backwards
           STRING CA-EMP-ID '99999999'
               DELIMITED BY SIZE INTO WS-BROWSE-KEY
           END-STRING

           EXEC CICS STARTBR
               FILE('PAYFILE')
               RIDFLD(WS-BROWSE-KEY)
               KEYLENGTH(14)
               GTEQ
               RESP(WS-RESP)
           END-EXEC

           EXEC CICS READPREV
               FILE('PAYFILE')
               INTO(PAYROLL-RECORD)
               RIDFLD(WS-BROWSE-KEY)
               KEYLENGTH(14)
               RESP(WS-RESP)
           END-EXEC

           EXEC CICS ENDBR
               FILE('PAYFILE')
           END-EXEC

           IF WS-RESP = DFHRESP(NORMAL)
              AND PAY-EMP-ID = CA-EMP-ID
               MOVE PAY-PERIOD-END TO CA-PAY-PERIOD
               PERFORM 3000-GET-EMPLOYEE-NAME
               PERFORM 5000-FORMAT-DISPLAY
               SET CA-INQUIRY TO TRUE
               MOVE 'LATEST PAYROLL PERIOD DISPLAYED'
                   TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           ELSE
               MOVE 'NO PAYROLL RECORDS FOR THIS EMPLOYEE'
                   TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           END-IF
           .

      ******************************************************************
      * 3000 - GET EMPLOYEE NAME FROM MASTER FILE
      ******************************************************************
       3000-GET-EMPLOYEE-NAME.

           MOVE CA-EMP-ID TO EMP-ID

           EXEC CICS READ
               FILE('EMPFILE')
               INTO(EMPLOYEE-RECORD)
               RIDFLD(EMP-ID)
               KEYLENGTH(6)
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE SPACES TO EMP-LAST-NAME
               MOVE SPACES TO EMP-FIRST-NAME
               MOVE SPACES TO EMP-DEPT-CODE
           END-IF
           .

      ******************************************************************
      * 5000 - FORMAT PAYROLL DATA FOR DISPLAY
      ******************************************************************
       5000-FORMAT-DISPLAY.

           MOVE FUNCTION CURRENT-DATE(1:8) TO WS-CURRENT-DATE
           MOVE WS-CURRENT-DATE TO DTEFLDO
           MOVE CA-EMP-ID TO EMPIDO
           MOVE CA-PAY-PERIOD TO PAYPERO

      * Employee info
           STRING EMP-LAST-NAME DELIMITED BY SPACES
                  ', '          DELIMITED BY SIZE
                  EMP-FIRST-NAME DELIMITED BY SPACES
               INTO ENAMEO
           END-STRING
           MOVE EMP-DEPT-CODE TO EDEPTO

      * Hours
           MOVE PAY-REG-HOURS     TO WS-EDIT-HOURS
           MOVE WS-EDIT-HOURS     TO REGHRSO
           MOVE PAY-OT-HOURS      TO WS-EDIT-HOURS
           MOVE WS-EDIT-HOURS     TO OTHRSO
           MOVE PAY-HOLIDAY-HOURS TO WS-EDIT-HOURS
           MOVE WS-EDIT-HOURS     TO HOLHRSO
           MOVE PAY-SICK-HOURS    TO WS-EDIT-HOURS
           MOVE WS-EDIT-HOURS     TO SIKHRSO
           MOVE PAY-VACATION-HOURS TO WS-EDIT-HOURS
           MOVE WS-EDIT-HOURS     TO VACHRSO
           MOVE PAY-PERSONAL-HOURS TO WS-EDIT-HOURS
           MOVE WS-EDIT-HOURS     TO PERHRSO

      * Earnings
           MOVE PAY-REG-PAY   TO WS-EDIT-AMOUNT
           MOVE WS-EDIT-AMOUNT TO REGPAYO
           MOVE PAY-OT-PAY    TO WS-EDIT-AMOUNT
           MOVE WS-EDIT-AMOUNT TO OTPAYO
           MOVE PAY-GROSS-PAY TO WS-EDIT-AMOUNT
           MOVE WS-EDIT-AMOUNT TO GROSPYO

      * Taxes
           MOVE PAY-FED-TAX   TO WS-EDIT-TAX
           MOVE WS-EDIT-TAX   TO FEDTAXO
           MOVE PAY-STATE-TAX TO WS-EDIT-TAX
           MOVE WS-EDIT-TAX   TO STTTAXO
           MOVE PAY-FICA-SS   TO WS-EDIT-TAX
           MOVE WS-EDIT-TAX   TO FICASSO
           MOVE PAY-FICA-MED  TO WS-EDIT-TAX
           MOVE WS-EDIT-TAX   TO FICAMDO
           MOVE PAY-401K-DEDUCT TO WS-EDIT-TAX
           MOVE WS-EDIT-TAX   TO K401DTO
           MOVE PAY-HEALTH-DEDUCT TO WS-EDIT-TAX
           MOVE WS-EDIT-TAX   TO HLTHDTO

           MOVE PAY-TOTAL-TAX TO WS-EDIT-AMOUNT
           MOVE WS-EDIT-AMOUNT TO TOTTAXO
           MOVE PAY-NET-PAY   TO WS-EDIT-AMOUNT
           MOVE WS-EDIT-AMOUNT TO NETPAYO

      * Check info
           MOVE PAY-CHECK-NUMBER TO CHKNUMO
           MOVE PAY-CHECK-DATE   TO CHKDTEO
           MOVE PAY-DIRECT-DEP   TO DIRDEPO

      * Status
           EVALUATE TRUE
               WHEN PAY-PENDING
                   MOVE 'PENDING'    TO WS-EDIT-STATUS
               WHEN PAY-CALCULATED
                   MOVE 'CALCULATED' TO WS-EDIT-STATUS
               WHEN PAY-APPROVED
                   MOVE 'APPROVED'   TO WS-EDIT-STATUS
               WHEN PAY-PAID
                   MOVE 'PAID'       TO WS-EDIT-STATUS
               WHEN PAY-VOIDED
                   MOVE 'VOIDED'     TO WS-EDIT-STATUS
               WHEN OTHER
                   MOVE 'UNKNOWN'    TO WS-EDIT-STATUS
           END-EVALUATE
           MOVE WS-EDIT-STATUS TO PAYSTSO
           .

      ******************************************************************
      * 9000 - SEND MAP (ERASE)
      ******************************************************************
       9000-SEND-MAP.

           EXEC CICS SEND MAP(WS-MAP-NAME)
               MAPSET(WS-MAPSET-NAME)
               FROM(PYINQM1O)
               ERASE
               RESP(WS-RESP)
           END-EXEC
           .

      ******************************************************************
      * 9100 - SEND MAP DATAONLY
      ******************************************************************
       9100-SEND-MAP-DATAONLY.

           MOVE WS-MESSAGE TO MSGO

           EXEC CICS SEND MAP(WS-MAP-NAME)
               MAPSET(WS-MAPSET-NAME)
               FROM(PYINQM1O)
               DATAONLY
               RESP(WS-RESP)
           END-EXEC
           .

      ******************************************************************
      * 9200 - RECEIVE MAP
      ******************************************************************
       9200-RECEIVE-MAP.

           EXEC CICS RECEIVE MAP(WS-MAP-NAME)
               MAPSET(WS-MAPSET-NAME)
               INTO(PYINQM1I)
               RESP(WS-RESP)
           END-EXEC
           .
