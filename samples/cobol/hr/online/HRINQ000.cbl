       IDENTIFICATION DIVISION.
       PROGRAM-ID. HRINQ000.
      ******************************************************************
      * HRINQ000 - EMPLOYEE INQUIRY PROGRAM
      *
      * CICS ONLINE TRANSACTION: HINQ
      * BMS MAP: HRINQMP / HRINQM1
      *
      * FUNCTION: Allows users to inquire on employee records
      *           stored in the Employee Master VSAM KSDS file.
      *           Supports browse forward/backward by employee ID.
      *
      * FILES:    EMPFILE  - Employee Master VSAM KSDS
      *           DPTFILE  - Department Master VSAM KSDS
      *
      * TRANS:    HINQ     - Inquiry transaction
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
           05  WS-COMMAREA-LEN    PIC S9(04) COMP VALUE +100.
           05  WS-MAP-NAME         PIC X(08) VALUE 'HRINQM1'.
           05  WS-MAPSET-NAME      PIC X(08) VALUE 'HRINQMP'.
           05  WS-TRANS-ID         PIC X(04) VALUE 'HINQ'.
           05  WS-PROGRAM-NAME     PIC X(08) VALUE 'HRINQ000'.

       01  WS-FLAGS.
           05  WS-FIRST-TIME-FLAG  PIC X(01) VALUE 'Y'.
               88  FIRST-TIME      VALUE 'Y'.
               88  NOT-FIRST-TIME  VALUE 'N'.
           05  WS-BROWSE-FLAG      PIC X(01) VALUE 'N'.
               88  BROWSE-ACTIVE   VALUE 'Y'.
               88  BROWSE-INACTIVE VALUE 'N'.
           05  WS-FOUND-FLAG       PIC X(01) VALUE 'N'.
               88  RECORD-FOUND    VALUE 'Y'.
               88  RECORD-NOT-FOUND VALUE 'N'.

       01  WS-DATE-FIELDS.
           05  WS-CURRENT-DATE.
               10  WS-CURR-YYYY   PIC 9(04).
               10  WS-CURR-MM     PIC 9(02).
               10  WS-CURR-DD     PIC 9(02).
           05  WS-DISPLAY-DATE     PIC X(10).
           05  WS-FORMAT-DATE      PIC X(10).

       01  WS-EDIT-FIELDS.
           05  WS-EDIT-SSN         PIC X(11).
           05  WS-EDIT-PHONE       PIC X(12).
           05  WS-EDIT-SALARY      PIC ZZZ,ZZZ,ZZ9.99.
           05  WS-EDIT-STATUS      PIC X(12).
           05  WS-EDIT-PAYTYPE     PIC X(08).

       01  WS-MESSAGE              PIC X(60) VALUE SPACES.

      * Communication area for pseudo-conversational processing
       01  WS-COMMAREA.
           05  CA-EMP-ID           PIC X(06).
           05  CA-FUNCTION         PIC X(01).
               88  CA-INQUIRY      VALUE 'I'.
               88  CA-BROWSE       VALUE 'B'.
           05  CA-BROWSE-KEY       PIC X(06).
           05  FILLER              PIC X(87).

      * Employee record from copybook
           COPY EMPRECRD.

      * Department record from copybook
           COPY DEPTRECRD.

      * Error messages
           COPY ERRMSG.

      * BMS map I/O area
       01  HRINQM1I.
           COPY HRINQM1.
       01  HRINQM1O REDEFINES HRINQM1I.
           COPY HRINQM1.

       LINKAGE SECTION.
       01  DFHCOMMAREA             PIC X(100).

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
      * 1000 - FIRST TIME PROCESSING
      *        Send empty map to screen
      ******************************************************************
       1000-FIRST-TIME.

           MOVE FUNCTION CURRENT-DATE(1:8) TO WS-CURRENT-DATE
           PERFORM 8000-FORMAT-DATE
           INITIALIZE HRINQM1O
           MOVE WS-DISPLAY-DATE TO DTEFLDO
           MOVE 'ENTER EMPLOYEE ID AND PRESS ENTER' TO MSGO
           PERFORM 9000-SEND-MAP
           INITIALIZE WS-COMMAREA
           .

      ******************************************************************
      * 2000 - PROCESS INPUT FROM SCREEN
      ******************************************************************
       2000-PROCESS-INPUT.

           EVALUATE EIBAID
               WHEN DFHPF3
                   PERFORM 2100-EXIT-PROGRAM
               WHEN DFHPF5
                   PERFORM 2200-START-BROWSE
               WHEN DFHPF7
                   PERFORM 2300-BROWSE-PREV
               WHEN DFHPF8
                   PERFORM 2400-BROWSE-NEXT
               WHEN DFHENTER
                   PERFORM 2500-INQUIRE-EMPLOYEE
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
      * 2200 - START BROWSE MODE
      ******************************************************************
       2200-START-BROWSE.

           PERFORM 9200-RECEIVE-MAP

           IF EMPIDL > 0
               MOVE EMPIDI TO CA-BROWSE-KEY
           ELSE
               MOVE LOW-VALUES TO CA-BROWSE-KEY
           END-IF

           EXEC CICS STARTBR
               FILE('EMPFILE')
               RIDFLD(CA-BROWSE-KEY)
               KEYLENGTH(6)
               RESP(WS-RESP)
           END-EXEC

           EVALUATE WS-RESP
               WHEN DFHRESP(NORMAL)
                   PERFORM 2400-BROWSE-NEXT
                   SET CA-BROWSE TO TRUE
               WHEN DFHRESP(NOTFND)
                   MOVE 'NO RECORDS FOUND FOR BROWSE'
                       TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
               WHEN OTHER
                   MOVE 'BROWSE START ERROR' TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
           END-EVALUATE
           .

      ******************************************************************
      * 2300 - BROWSE PREVIOUS RECORD
      ******************************************************************
       2300-BROWSE-PREV.

           MOVE CA-BROWSE-KEY TO EMP-ID

           EXEC CICS READPREV
               FILE('EMPFILE')
               INTO(EMPLOYEE-RECORD)
               RIDFLD(EMP-ID)
               KEYLENGTH(6)
               RESP(WS-RESP)
           END-EXEC

           EVALUATE WS-RESP
               WHEN DFHRESP(NORMAL)
                   MOVE EMP-ID TO CA-EMP-ID
                   MOVE EMP-ID TO CA-BROWSE-KEY
                   PERFORM 5000-FORMAT-DISPLAY
                   MOVE 'BROWSE PREV - RECORD DISPLAYED'
                       TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
               WHEN DFHRESP(ENDFILE)
                   MOVE 'BEGINNING OF FILE REACHED'
                       TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
               WHEN OTHER
                   MOVE 'BROWSE ERROR OCCURRED' TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
           END-EVALUATE
           .

      ******************************************************************
      * 2400 - BROWSE NEXT RECORD
      ******************************************************************
       2400-BROWSE-NEXT.

           MOVE CA-BROWSE-KEY TO EMP-ID

           EXEC CICS READNEXT
               FILE('EMPFILE')
               INTO(EMPLOYEE-RECORD)
               RIDFLD(EMP-ID)
               KEYLENGTH(6)
               RESP(WS-RESP)
           END-EXEC

           EVALUATE WS-RESP
               WHEN DFHRESP(NORMAL)
                   MOVE EMP-ID TO CA-EMP-ID
                   MOVE EMP-ID TO CA-BROWSE-KEY
                   PERFORM 5000-FORMAT-DISPLAY
                   MOVE 'BROWSE NEXT - RECORD DISPLAYED'
                       TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
               WHEN DFHRESP(ENDFILE)
                   MOVE 'END OF FILE REACHED' TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
               WHEN OTHER
                   MOVE 'BROWSE ERROR OCCURRED' TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
           END-EVALUATE
           .

      ******************************************************************
      * 2500 - INQUIRE ON SPECIFIC EMPLOYEE
      ******************************************************************
       2500-INQUIRE-EMPLOYEE.

           PERFORM 9200-RECEIVE-MAP

           IF EMPIDL = 0
               MOVE 'PLEASE ENTER AN EMPLOYEE ID' TO WS-MESSAGE
               PERFORM 9100-SEND-MAP-DATAONLY
               GO TO 2500-EXIT
           END-IF

           MOVE EMPIDI TO EMP-ID
           MOVE EMPIDI TO CA-EMP-ID

           EXEC CICS READ
               FILE('EMPFILE')
               INTO(EMPLOYEE-RECORD)
               RIDFLD(EMP-ID)
               KEYLENGTH(6)
               RESP(WS-RESP)
           END-EXEC

           EVALUATE WS-RESP
               WHEN DFHRESP(NORMAL)
                   PERFORM 3000-GET-DEPARTMENT
                   PERFORM 5000-FORMAT-DISPLAY
                   MOVE 'EMPLOYEE RECORD FOUND' TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
               WHEN DFHRESP(NOTFND)
                   MOVE ERR-MSG-NOT-FOUND TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
               WHEN OTHER
                   MOVE ERR-MSG-FILE-ERROR TO WS-MESSAGE
                   PERFORM 9100-SEND-MAP-DATAONLY
           END-EVALUATE
           .

       2500-EXIT.
           EXIT.

      ******************************************************************
      * 3000 - GET DEPARTMENT NAME FOR DISPLAY
      ******************************************************************
       3000-GET-DEPARTMENT.

           MOVE EMP-DEPT-CODE TO DEPT-CODE

           EXEC CICS READ
               FILE('DPTFILE')
               INTO(DEPARTMENT-RECORD)
               RIDFLD(DEPT-CODE)
               KEYLENGTH(4)
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE 'UNKNOWN' TO DEPT-NAME
           END-IF
           .

      ******************************************************************
      * 5000 - FORMAT EMPLOYEE DATA FOR DISPLAY
      ******************************************************************
       5000-FORMAT-DISPLAY.

           MOVE FUNCTION CURRENT-DATE(1:8) TO WS-CURRENT-DATE
           PERFORM 8000-FORMAT-DATE
           MOVE WS-DISPLAY-DATE TO DTEFLDO

           MOVE EMP-ID          TO EMPIDO
           MOVE EMP-LAST-NAME   TO LNAMEO
           MOVE EMP-FIRST-NAME  TO FNAMEO
           MOVE EMP-MIDDLE-INIT TO MINITO

      * Format SSN as XXX-XX-XXXX
           STRING EMP-SSN(1:3) '-' EMP-SSN(4:2) '-' EMP-SSN(6:4)
               DELIMITED BY SIZE
               INTO WS-EDIT-SSN
           END-STRING
           MOVE WS-EDIT-SSN TO SSNO

      * Format date of birth
           MOVE EMP-DATE-OF-BIRTH TO WS-CURRENT-DATE
           PERFORM 8000-FORMAT-DATE
           MOVE WS-DISPLAY-DATE TO DOBO

           MOVE EMP-GENDER TO GENDERO

      * Address fields
           MOVE EMP-STREET-ADDR-1 TO ADDR1O
           MOVE EMP-STREET-ADDR-2 TO ADDR2O
           MOVE EMP-CITY          TO CITYO
           MOVE EMP-STATE         TO STATEO
           MOVE EMP-ZIP-CODE      TO ZIPCDO

      * Format phone as XXX-XXX-XXXX
           STRING EMP-PHONE-HOME(1:3) '-'
                  EMP-PHONE-HOME(4:3) '-'
                  EMP-PHONE-HOME(7:4)
               DELIMITED BY SIZE
               INTO WS-EDIT-PHONE
           END-STRING
           MOVE WS-EDIT-PHONE TO PHONEO
           MOVE EMP-EMAIL TO EMAILO

      * Employment fields
           MOVE EMP-DEPT-CODE  TO DEPTCDO
           MOVE DEPT-NAME      TO DEPTNMO
           MOVE EMP-JOB-TITLE  TO JTITLEO
           MOVE EMP-JOB-GRADE  TO JGRADEO

           MOVE EMP-HIRE-DATE TO WS-CURRENT-DATE
           PERFORM 8000-FORMAT-DATE
           MOVE WS-DISPLAY-DATE TO HIREDO

      * Format status description
           EVALUATE TRUE
               WHEN EMP-ACTIVE
                   MOVE 'ACTIVE'     TO WS-EDIT-STATUS
               WHEN EMP-INACTIVE
                   MOVE 'INACTIVE'   TO WS-EDIT-STATUS
               WHEN EMP-TERMINATED
                   MOVE 'TERMINATED' TO WS-EDIT-STATUS
               WHEN EMP-ON-LEAVE
                   MOVE 'ON LEAVE'   TO WS-EDIT-STATUS
               WHEN OTHER
                   MOVE 'UNKNOWN'    TO WS-EDIT-STATUS
           END-EVALUATE
           MOVE WS-EDIT-STATUS TO STATUSO

      * Compensation fields
           IF EMP-SALARIED
               MOVE EMP-ANNUAL-SALARY TO WS-EDIT-SALARY
               MOVE 'SALARIED' TO WS-EDIT-PAYTYPE
           ELSE
               MOVE EMP-HOURLY-RATE TO WS-EDIT-SALARY
               MOVE 'HOURLY'   TO WS-EDIT-PAYTYPE
           END-IF
           MOVE WS-EDIT-SALARY  TO SALARYO
           MOVE WS-EDIT-PAYTYPE TO PAYTYPO
           .

      ******************************************************************
      * 8000 - FORMAT DATE YYYYMMDD TO MM/DD/YYYY
      ******************************************************************
       8000-FORMAT-DATE.

           STRING WS-CURR-MM '/' WS-CURR-DD '/' WS-CURR-YYYY
               DELIMITED BY SIZE
               INTO WS-DISPLAY-DATE
           END-STRING
           .

      ******************************************************************
      * 9000 - SEND MAP (ERASE)
      ******************************************************************
       9000-SEND-MAP.

           EXEC CICS SEND MAP(WS-MAP-NAME)
               MAPSET(WS-MAPSET-NAME)
               FROM(HRINQM1O)
               ERASE
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
               EXEC CICS ABEND
                   ABCODE('HIMS')
               END-EXEC
           END-IF
           .

      ******************************************************************
      * 9100 - SEND MAP DATAONLY (NO ERASE)
      ******************************************************************
       9100-SEND-MAP-DATAONLY.

           MOVE WS-MESSAGE TO MSGO

           EXEC CICS SEND MAP(WS-MAP-NAME)
               MAPSET(WS-MAPSET-NAME)
               FROM(HRINQM1O)
               DATAONLY
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
               EXEC CICS ABEND
                   ABCODE('HIMD')
               END-EXEC
           END-IF
           .

      ******************************************************************
      * 9200 - RECEIVE MAP
      ******************************************************************
       9200-RECEIVE-MAP.

           EXEC CICS RECEIVE MAP(WS-MAP-NAME)
               MAPSET(WS-MAPSET-NAME)
               INTO(HRINQM1I)
               RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
              AND WS-RESP NOT = DFHRESP(MAPFAIL)
               MOVE ERR-MSG-MAP-FAIL TO WS-MESSAGE
           END-IF
           .
