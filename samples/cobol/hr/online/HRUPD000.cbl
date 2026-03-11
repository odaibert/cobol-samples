       IDENTIFICATION DIVISION.
       PROGRAM-ID. HRUPD000.
      ******************************************************************
      * HRUPD000 - EMPLOYEE MAINTENANCE PROGRAM
      *
      * CICS ONLINE TRANSACTION: HUPD
      * BMS MAP: HRUPDMP / HRUPDM1
      *
      * FUNCTION: Add, Update, Delete, and View employee records
      *           in the Employee Master VSAM KSDS file.
      *           Uses pseudo-conversational design with COMMAREA.
      *
      * FILES:    EMPFILE  - Employee Master VSAM KSDS
      *           DPTFILE  - Department Master VSAM KSDS
      *
      * TRANS:    HUPD     - Maintenance transaction
      *
      * DATE:     2024-01-15
      * AUTHOR:   HR SYSTEMS TEAM
      ******************************************************************
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.

       01  WS-PROGRAM-FIELDS.
           05  WS-RESP             PIC S9(08) COMP.
           05  WS-RESP2            PIC S9(08) COMP.
           05  WS-COMMAREA-LEN    PIC S9(04) COMP VALUE +120.
           05  WS-MAP-NAME         PIC X(08) VALUE 'HRUPDM1'.
           05  WS-MAPSET-NAME      PIC X(08) VALUE 'HRUPDMP'.
           05  WS-TRANS-ID         PIC X(04) VALUE 'HUPD'.
           05  WS-PROGRAM-NAME     PIC X(08) VALUE 'HRUPD000'.
           05  WS-RECORD-LENGTH    PIC S9(04) COMP VALUE +500.

       01  WS-FLAGS.
           05  WS-VALID-FLAG       PIC X(01) VALUE 'Y'.
               88  DATA-IS-VALID   VALUE 'Y'.
               88  DATA-NOT-VALID  VALUE 'N'.
           05  WS-CONFIRM-FLAG     PIC X(01) VALUE 'N'.
               88  NEEDS-CONFIRM   VALUE 'Y'.
               88  NO-CONFIRM      VALUE 'N'.

       01  WS-DATE-FIELDS.
           05  WS-CURRENT-DATE     PIC X(08).
           05  WS-CURRENT-TIME     PIC X(06).
           05  WS-ABSTIME          PIC S9(15) COMP-3.

       01  WS-EDIT-FIELDS.
           05  WS-EDIT-SALARY      PIC S9(09)V99.
           05  WS-EDIT-401K        PIC 9(02)V99.
           05  WS-EDIT-EXEMPTIONS  PIC 9(02).

       01  WS-MESSAGE              PIC X(70) VALUE SPACES.
       01  WS-CONFIRM-MSG          PIC X(50) VALUE SPACES.

      * Communication area for pseudo-conversational processing
       01  WS-COMMAREA.
           05  CA-EMP-ID           PIC X(06).
           05  CA-ACTION           PIC X(01).
               88  CA-ADD          VALUE 'A'.
               88  CA-UPDATE       VALUE 'U'.
               88  CA-DELETE       VALUE 'D'.
               88  CA-VIEW         VALUE 'V'.
           05  CA-STATE            PIC X(01).
               88  CA-INITIAL      VALUE 'I'.
               88  CA-DATA-ENTRY   VALUE 'E'.
               88  CA-CONFIRM      VALUE 'C'.
           05  CA-USERID           PIC X(08).
           05  FILLER              PIC X(104).

      * Employee record from copybook
           COPY EMPRECRD.

      * Department record for validation
           COPY DEPTRECRD.

      * Error messages
           COPY ERRMSG.

      * BMS map I/O area
       01  HRUPDM1I.
           COPY HRUPDM1.
       01  HRUPDM1O REDEFINES HRUPDM1I.
           COPY HRUPDM1.

       LINKAGE SECTION.
       01  DFHCOMMAREA             PIC X(120).

       PROCEDURE DIVISION.
      ******************************************************************
      * MAIN CONTROL LOGIC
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
      * 1000 - FIRST TIME - SEND INITIAL SCREEN
      ******************************************************************
       1000-FIRST-TIME.

           EXEC CICS ASSIGN
               USERID(CA-USERID)
           END-EXEC

           INITIALIZE HRUPDM1O
           PERFORM 8100-GET-CURRENT-DATE
           MOVE WS-CURRENT-DATE TO DTEFLDO
           MOVE 'ENTER ACTION AND EMPLOYEE ID, THEN PRESS ENTER'
               TO MSGO
           PERFORM 9000-SEND-MAP
           INITIALIZE WS-COMMAREA
           SET CA-INITIAL TO TRUE
           .

      ******************************************************************
      * 2000 - PROCESS INPUT BASED ON AID KEY
      ******************************************************************
       2000-PROCESS-INPUT.

           EVALUATE EIBAID
               WHEN DFHPF3
                   PERFORM 2100-EXIT-PROGRAM
               WHEN DFHPF5
                   PERFORM 2500-CONFIRM-ACTION
               WHEN DFHENTER
                   PERFORM 2200-PROCESS-ENTER
               WHEN DFHCLEAR
                   PERFORM 1000-FIRST-TIME
               WHEN OTHER
                   MOVE 'INVALID KEY PRESSED' TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
           END-EVALUATE
           .

      ******************************************************************
      * 2100 - EXIT PROGRAM
      ******************************************************************
       2100-EXIT-PROGRAM.

           EXEC CICS SEND CONTROL
               ERASE
               FREEKB
           END-EXEC

           EXEC CICS RETURN
           END-EXEC
           .

      ******************************************************************
      * 2200 - PROCESS ENTER KEY BASED ON STATE
      ******************************************************************
       2200-PROCESS-ENTER.

           PERFORM 9200-RECEIVE-MAP

           EVALUATE TRUE
               WHEN CA-INITIAL
                   PERFORM 3000-VALIDATE-ACTION
               WHEN CA-DATA-ENTRY
                   PERFORM 4000-PROCESS-DATA
               WHEN CA-CONFIRM
                   MOVE 'PRESS PF5 TO CONFIRM OR CLEAR TO CANCEL'
                       TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
           END-EVALUATE
           .

      ******************************************************************
      * 2500 - CONFIRM ACTION (PF5)
      ******************************************************************
       2500-CONFIRM-ACTION.

           IF NOT CA-CONFIRM
               MOVE 'NO PENDING ACTION TO CONFIRM'
                   TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
               GO TO 2500-EXIT
           END-IF

           EVALUATE TRUE
               WHEN CA-ADD
                   PERFORM 6000-WRITE-RECORD
               WHEN CA-UPDATE
                   PERFORM 6100-REWRITE-RECORD
               WHEN CA-DELETE
                   PERFORM 6200-DELETE-RECORD
           END-EVALUATE

           SET CA-INITIAL TO TRUE
           .

       2500-EXIT.
           EXIT.

      ******************************************************************
      * 3000 - VALIDATE ACTION CODE AND EMPLOYEE ID
      ******************************************************************
       3000-VALIDATE-ACTION.

           IF ACTEFLDI NOT = 'A' AND 'U' AND 'D' AND 'V'
               MOVE 'INVALID ACTION CODE - USE A/U/D/V'
                   TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
               GO TO 3000-EXIT
           END-IF

           IF EMPIDL = 0
               MOVE 'EMPLOYEE ID IS REQUIRED' TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
               GO TO 3000-EXIT
           END-IF

           MOVE EMPIDI    TO CA-EMP-ID
           MOVE ACTEFLDI  TO CA-ACTION

           EVALUATE CA-ACTION
               WHEN 'A'
                   PERFORM 3100-VALIDATE-ADD
               WHEN 'U'
                   PERFORM 3200-VALIDATE-UPDATE
               WHEN 'D'
                   PERFORM 3300-VALIDATE-DELETE
               WHEN 'V'
                   PERFORM 3400-VIEW-RECORD
           END-EVALUATE
           .

       3000-EXIT.
           EXIT.

      ******************************************************************
      * 3100 - VALIDATE ADD - ENSURE RECORD DOES NOT EXIST
      ******************************************************************
       3100-VALIDATE-ADD.

           MOVE CA-EMP-ID TO EMP-ID

           EXEC CICS READ
               FILE('EMPFILE')
               INTO(EMPLOYEE-RECORD)
               RIDFLD(EMP-ID)
               KEYLENGTH(6)
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP = DFHRESP(NORMAL)
               MOVE ERR-MSG-DUPLICATE TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           ELSE IF WS-RESP = DFHRESP(NOTFND)
               SET CA-DATA-ENTRY TO TRUE
               MOVE 'ENTER EMPLOYEE DATA AND PRESS ENTER'
                   TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           ELSE
               MOVE ERR-MSG-FILE-ERROR TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           END-IF
           .

      ******************************************************************
      * 3200 - VALIDATE UPDATE - READ EXISTING RECORD FOR UPDATE
      ******************************************************************
       3200-VALIDATE-UPDATE.

           MOVE CA-EMP-ID TO EMP-ID

           EXEC CICS READ
               FILE('EMPFILE')
               INTO(EMPLOYEE-RECORD)
               RIDFLD(EMP-ID)
               KEYLENGTH(6)
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP = DFHRESP(NORMAL)
               PERFORM 5000-POPULATE-MAP-FROM-RECORD
               SET CA-DATA-ENTRY TO TRUE
               MOVE 'MODIFY FIELDS AND PRESS ENTER'
                   TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           ELSE IF WS-RESP = DFHRESP(NOTFND)
               MOVE ERR-MSG-NOT-FOUND TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           ELSE
               MOVE ERR-MSG-FILE-ERROR TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           END-IF
           .

      ******************************************************************
      * 3300 - VALIDATE DELETE - READ RECORD AND SHOW FOR CONFIRM
      ******************************************************************
       3300-VALIDATE-DELETE.

           MOVE CA-EMP-ID TO EMP-ID

           EXEC CICS READ
               FILE('EMPFILE')
               INTO(EMPLOYEE-RECORD)
               RIDFLD(EMP-ID)
               KEYLENGTH(6)
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP = DFHRESP(NORMAL)
               PERFORM 5000-POPULATE-MAP-FROM-RECORD
               SET CA-CONFIRM TO TRUE
               MOVE 'PRESS PF5 TO CONFIRM DELETE' TO CNFRMO
               MOVE 'RECORD DISPLAYED - CONFIRM DELETION'
                   TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           ELSE IF WS-RESP = DFHRESP(NOTFND)
               MOVE ERR-MSG-NOT-FOUND TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           ELSE
               MOVE ERR-MSG-FILE-ERROR TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           END-IF
           .

      ******************************************************************
      * 3400 - VIEW RECORD (READ ONLY)
      ******************************************************************
       3400-VIEW-RECORD.

           MOVE CA-EMP-ID TO EMP-ID

           EXEC CICS READ
               FILE('EMPFILE')
               INTO(EMPLOYEE-RECORD)
               RIDFLD(EMP-ID)
               KEYLENGTH(6)
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP = DFHRESP(NORMAL)
               PERFORM 5000-POPULATE-MAP-FROM-RECORD
               MOVE 'RECORD DISPLAYED (VIEW ONLY)' TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           ELSE IF WS-RESP = DFHRESP(NOTFND)
               MOVE ERR-MSG-NOT-FOUND TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           ELSE
               MOVE ERR-MSG-FILE-ERROR TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           END-IF
           .

      ******************************************************************
      * 4000 - PROCESS DATA ENTRY - VALIDATE AND PREPARE RECORD
      ******************************************************************
       4000-PROCESS-DATA.

           SET DATA-IS-VALID TO TRUE
           PERFORM 4100-VALIDATE-PERSONAL-DATA
           PERFORM 4200-VALIDATE-EMPLOYMENT-DATA
           PERFORM 4300-VALIDATE-COMPENSATION-DATA

           IF DATA-IS-VALID
               PERFORM 4500-BUILD-RECORD
               SET CA-CONFIRM TO TRUE
               MOVE 'DATA VALIDATED - PF5 TO CONFIRM' TO CNFRMO
               MOVE 'REVIEW DATA AND PRESS PF5 TO SAVE'
                   TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           ELSE
               PERFORM 9100-SEND-MAP-DATAONLY
           END-IF
           .

      ******************************************************************
      * 4100 - VALIDATE PERSONAL DATA
      ******************************************************************
       4100-VALIDATE-PERSONAL-DATA.

           IF LNAMEL = 0
               MOVE 'LAST NAME IS REQUIRED' TO WS-MESSAGE
               SET DATA-NOT-VALID TO TRUE
           END-IF

           IF FNAMEL = 0
               MOVE 'FIRST NAME IS REQUIRED' TO WS-MESSAGE
               SET DATA-NOT-VALID TO TRUE
           END-IF

           IF SSNL NOT = 9
               MOVE 'SSN MUST BE 9 DIGITS' TO WS-MESSAGE
               SET DATA-NOT-VALID TO TRUE
           END-IF

           IF DOBL NOT = 8
               MOVE 'DOB MUST BE YYYYMMDD FORMAT' TO WS-MESSAGE
               SET DATA-NOT-VALID TO TRUE
           END-IF
           .

      ******************************************************************
      * 4200 - VALIDATE EMPLOYMENT DATA
      ******************************************************************
       4200-VALIDATE-EMPLOYMENT-DATA.

           IF NOT DATA-IS-VALID
               GO TO 4200-EXIT
           END-IF

           IF DEPTCDL = 0
               MOVE 'DEPARTMENT CODE IS REQUIRED' TO WS-MESSAGE
               SET DATA-NOT-VALID TO TRUE
               GO TO 4200-EXIT
           END-IF

      * Validate department exists
           MOVE DEPTCDI TO DEPT-CODE

           EXEC CICS READ
               FILE('DPTFILE')
               INTO(DEPARTMENT-RECORD)
               RIDFLD(DEPT-CODE)
               KEYLENGTH(4)
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE 'INVALID DEPARTMENT CODE' TO WS-MESSAGE
               SET DATA-NOT-VALID TO TRUE
           END-IF

           IF STATUSI NOT = 'A' AND 'I' AND 'T' AND 'L'
               MOVE 'STATUS MUST BE A/I/T/L' TO WS-MESSAGE
               SET DATA-NOT-VALID TO TRUE
           END-IF
           .

       4200-EXIT.
           EXIT.

      ******************************************************************
      * 4300 - VALIDATE COMPENSATION DATA
      ******************************************************************
       4300-VALIDATE-COMPENSATION-DATA.

           IF NOT DATA-IS-VALID
               GO TO 4300-EXIT
           END-IF

           IF PAYTYPI NOT = 'S' AND 'H'
               MOVE 'PAY TYPE MUST BE S=SALARIED OR H=HOURLY'
                   TO WS-MESSAGE
               SET DATA-NOT-VALID TO TRUE
           END-IF

           IF SALARYL = 0
               MOVE 'SALARY/RATE IS REQUIRED' TO WS-MESSAGE
               SET DATA-NOT-VALID TO TRUE
           END-IF

           IF PAYFQI NOT = 'W' AND 'B' AND 'M'
               MOVE 'PAY FREQUENCY MUST BE W/B/M'
                   TO WS-MESSAGE
               SET DATA-NOT-VALID TO TRUE
           END-IF
           .

       4300-EXIT.
           EXIT.

      ******************************************************************
      * 4500 - BUILD EMPLOYEE RECORD FROM MAP INPUT
      ******************************************************************
       4500-BUILD-RECORD.

           INITIALIZE EMPLOYEE-RECORD
           MOVE CA-EMP-ID        TO EMP-ID
           MOVE LNAMEI           TO EMP-LAST-NAME
           MOVE FNAMEI           TO EMP-FIRST-NAME
           MOVE MINITI           TO EMP-MIDDLE-INIT
           MOVE SSNI             TO EMP-SSN
           MOVE DOBI             TO EMP-DATE-OF-BIRTH
           MOVE GENDERI          TO EMP-GENDER
           MOVE MARITI           TO EMP-MARITAL-STATUS

           MOVE ADDR1I           TO EMP-STREET-ADDR-1
           MOVE ADDR2I           TO EMP-STREET-ADDR-2
           MOVE CITYI            TO EMP-CITY
           MOVE STATEI           TO EMP-STATE
           MOVE ZIPCDI           TO EMP-ZIP-CODE

           MOVE DEPTCDI          TO EMP-DEPT-CODE
           MOVE JTITLEI          TO EMP-JOB-TITLE
           MOVE JGRADEI          TO EMP-JOB-GRADE
           MOVE HIREDI           TO EMP-HIRE-DATE
           MOVE STATUSI          TO EMP-STATUS
           MOVE PAYTYPI          TO EMP-PAY-TYPE

           IF EMP-SALARIED
               COMPUTE EMP-ANNUAL-SALARY =
                   FUNCTION NUMVAL(SALARYI)
           ELSE
               COMPUTE EMP-HOURLY-RATE =
                   FUNCTION NUMVAL(SALARYI)
           END-IF

           MOVE PAYFQI           TO EMP-PAY-FREQUENCY

           COMPUTE EMP-FED-EXEMPTIONS =
               FUNCTION NUMVAL(FEDEXI)
           COMPUTE EMP-STATE-EXEMPTIONS =
               FUNCTION NUMVAL(STEXI)
           COMPUTE EMP-401K-PCT =
               FUNCTION NUMVAL(K401PI)
           MOVE HLTHI            TO EMP-HEALTH-PLAN
           MOVE DNTLI            TO EMP-DENTAL-PLAN
           MOVE VISNI            TO EMP-VISION-PLAN

      * Set audit fields
           PERFORM 8100-GET-CURRENT-DATE
           IF CA-ADD
               MOVE WS-CURRENT-DATE TO EMP-CREATED-DATE
               MOVE CA-USERID       TO EMP-CREATED-BY
           END-IF
           MOVE WS-CURRENT-DATE     TO EMP-UPDATED-DATE
           MOVE CA-USERID           TO EMP-UPDATED-BY
           .

      ******************************************************************
      * 5000 - POPULATE MAP FROM EMPLOYEE RECORD
      ******************************************************************
       5000-POPULATE-MAP-FROM-RECORD.

           MOVE EMP-ID             TO EMPIDO
           MOVE EMP-LAST-NAME      TO LNAMEO
           MOVE EMP-FIRST-NAME     TO FNAMEO
           MOVE EMP-MIDDLE-INIT    TO MINITO
           MOVE EMP-SSN            TO SSNO
           MOVE EMP-DATE-OF-BIRTH  TO DOBO
           MOVE EMP-GENDER         TO GENDERO
           MOVE EMP-MARITAL-STATUS TO MARITO
           MOVE EMP-STREET-ADDR-1  TO ADDR1O
           MOVE EMP-STREET-ADDR-2  TO ADDR2O
           MOVE EMP-CITY           TO CITYO
           MOVE EMP-STATE          TO STATEO
           MOVE EMP-ZIP-CODE       TO ZIPCDO
           MOVE EMP-DEPT-CODE      TO DEPTCDO
           MOVE EMP-JOB-TITLE      TO JTITLEO
           MOVE EMP-JOB-GRADE      TO JGRADEO
           MOVE EMP-HIRE-DATE      TO HIREDO
           MOVE EMP-STATUS         TO STATUSO
           MOVE EMP-PAY-TYPE       TO PAYTYPO
           MOVE EMP-PAY-FREQUENCY  TO PAYFQO

           IF EMP-SALARIED
               MOVE EMP-ANNUAL-SALARY TO WS-EDIT-SALARY
           ELSE
               MOVE EMP-HOURLY-RATE   TO WS-EDIT-SALARY
           END-IF
           MOVE WS-EDIT-SALARY TO SALARYO

           MOVE EMP-FED-EXEMPTIONS   TO FEDEXO
           MOVE EMP-STATE-EXEMPTIONS TO STEXO
           MOVE EMP-401K-PCT         TO K401PO
           MOVE EMP-HEALTH-PLAN      TO HLTHO
           MOVE EMP-DENTAL-PLAN      TO DNTLO
           MOVE EMP-VISION-PLAN      TO VISNO
           .

      ******************************************************************
      * 6000 - WRITE NEW RECORD TO VSAM
      ******************************************************************
       6000-WRITE-RECORD.

           EXEC CICS WRITE
               FILE('EMPFILE')
               FROM(EMPLOYEE-RECORD)
               RIDFLD(EMP-ID)
               KEYLENGTH(6)
               RESP(WS-RESP)
           END-EXEC

           EVALUATE WS-RESP
               WHEN DFHRESP(NORMAL)
                   MOVE ERR-MSG-ADD-OK TO WS-MESSAGE
                   MOVE SPACES TO CNFRMO
                   PERFORM 9100-SEND-MAP-DATAONLY
               WHEN DFHRESP(DUPREC)
                   MOVE ERR-MSG-DUPLICATE TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
               WHEN OTHER
                   MOVE ERR-MSG-FILE-ERROR TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
           END-EVALUATE
           .

      ******************************************************************
      * 6100 - REWRITE EXISTING RECORD
      ******************************************************************
       6100-REWRITE-RECORD.

           MOVE CA-EMP-ID TO EMP-ID

           EXEC CICS READ
               FILE('EMPFILE')
               INTO(EMPLOYEE-RECORD)
               RIDFLD(EMP-ID)
               KEYLENGTH(6)
               UPDATE
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE ERR-MSG-FILE-ERROR TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
               GO TO 6100-EXIT
           END-IF

      * Re-apply changes from map to record
           PERFORM 9200-RECEIVE-MAP
           PERFORM 4500-BUILD-RECORD

           EXEC CICS REWRITE
               FILE('EMPFILE')
               FROM(EMPLOYEE-RECORD)
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP = DFHRESP(NORMAL)
               MOVE ERR-MSG-UPDATE-OK TO WS-MESSAGE
               MOVE SPACES TO CNFRMO
               PERFORM 9100-SEND-MAP-DATAONLY
           ELSE
               MOVE ERR-MSG-FILE-ERROR TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           END-IF
           .

       6100-EXIT.
           EXIT.

      ******************************************************************
      * 6200 - DELETE RECORD FROM VSAM
      ******************************************************************
       6200-DELETE-RECORD.

           MOVE CA-EMP-ID TO EMP-ID

           EXEC CICS DELETE
               FILE('EMPFILE')
               RIDFLD(EMP-ID)
               KEYLENGTH(6)
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP = DFHRESP(NORMAL)
               MOVE ERR-MSG-DELETE-OK TO WS-MESSAGE
               INITIALIZE HRUPDM1O
               MOVE WS-MESSAGE TO MSGO
               PERFORM 9000-SEND-MAP
               SET CA-INITIAL TO TRUE
           ELSE
               MOVE ERR-MSG-FILE-ERROR TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
           END-IF
           .

      ******************************************************************
      * 8100 - GET CURRENT DATE AND TIME
      ******************************************************************
       8100-GET-CURRENT-DATE.

           EXEC CICS ASKTIME
               ABSTIME(WS-ABSTIME)
           END-EXEC

           EXEC CICS FORMATTIME
               ABSTIME(WS-ABSTIME)
               YYYYMMDD(WS-CURRENT-DATE)
               TIME(WS-CURRENT-TIME)
           END-EXEC
           .

      ******************************************************************
      * 9000 - SEND MAP WITH ERASE
      ******************************************************************
       9000-SEND-MAP.

           EXEC CICS SEND MAP(WS-MAP-NAME)
               MAPSET(WS-MAPSET-NAME)
               FROM(HRUPDM1O)
               ERASE
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
               EXEC CICS ABEND
                   ABCODE('HUMS')
               END-EXEC
           END-IF
           .

      ******************************************************************
      * 9100 - SEND MAP DATAONLY
      ******************************************************************
       9100-SEND-MAP-DATAONLY.

           MOVE WS-MESSAGE TO MSGO

           EXEC CICS SEND MAP(WS-MAP-NAME)
               MAPSET(WS-MAPSET-NAME)
               FROM(HRUPDM1O)
               DATAONLY
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
               EXEC CICS ABEND
                   ABCODE('HUMD')
               END-EXEC
           END-IF
           .

      ******************************************************************
      * 9200 - RECEIVE MAP
      ******************************************************************
       9200-RECEIVE-MAP.

           EXEC CICS RECEIVE MAP(WS-MAP-NAME)
               MAPSET(WS-MAPSET-NAME)
               INTO(HRUPDM1I)
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
              AND WS-RESP NOT = DFHRESP(MAPFAIL)
               MOVE ERR-MSG-MAP-FAIL TO WS-MESSAGE
           END-IF
           .
