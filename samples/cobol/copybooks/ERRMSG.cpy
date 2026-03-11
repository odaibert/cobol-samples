      ******************************************************************
      * ERRMSG - Common Error Message Definitions
      * Used across HR and Payroll programs
      ******************************************************************
       01  ERROR-MESSAGES.
           05  ERR-MSG-NOT-FOUND        PIC X(40)
               VALUE 'RECORD NOT FOUND                        '.
           05  ERR-MSG-DUPLICATE        PIC X(40)
               VALUE 'DUPLICATE RECORD EXISTS                  '.
           05  ERR-MSG-INVALID-KEY      PIC X(40)
               VALUE 'INVALID KEY VALUE ENTERED                '.
           05  ERR-MSG-FILE-ERROR       PIC X(40)
               VALUE 'FILE I/O ERROR OCCURRED                  '.
           05  ERR-MSG-INVALID-DATA     PIC X(40)
               VALUE 'INVALID DATA ENTERED                     '.
           05  ERR-MSG-UPDATE-OK        PIC X(40)
               VALUE 'RECORD UPDATED SUCCESSFULLY              '.
           05  ERR-MSG-ADD-OK           PIC X(40)
               VALUE 'RECORD ADDED SUCCESSFULLY                '.
           05  ERR-MSG-DELETE-OK        PIC X(40)
               VALUE 'RECORD DELETED SUCCESSFULLY              '.
           05  ERR-MSG-AUTH-FAIL        PIC X(40)
               VALUE 'NOT AUTHORIZED FOR THIS FUNCTION         '.
           05  ERR-MSG-COMM-ERROR       PIC X(40)
               VALUE 'COMMUNICATION ERROR - TRY AGAIN          '.
           05  ERR-MSG-MAP-FAIL         PIC X(40)
               VALUE 'MAP SEND/RECEIVE FAILED                  '.
           05  ERR-MSG-BLANK            PIC X(40)
               VALUE SPACES.
