      ******************************************************************
      * DEPTRECRD - Department Master Record Layout
      * Used by HR system for department lookups
      * VSAM KSDS - Primary Key: DEPT-CODE
      ******************************************************************
       01  DEPARTMENT-RECORD.
           05  DEPT-CODE                PIC X(04).
           05  DEPT-NAME                PIC X(30).
           05  DEPT-MANAGER-ID          PIC X(06).
           05  DEPT-COST-CENTER         PIC X(06).
           05  DEPT-DIVISION            PIC X(04).
           05  DEPT-LOCATION-CODE       PIC X(04).
           05  DEPT-BUDGET-AMOUNT       PIC S9(11)V99 COMP-3.
           05  DEPT-HEADCOUNT           PIC 9(04).
           05  DEPT-STATUS              PIC X(01).
               88  DEPT-ACTIVE          VALUE 'A'.
               88  DEPT-INACTIVE        VALUE 'I'.
           05  DEPT-CREATED-DATE        PIC X(08).
           05  DEPT-UPDATED-DATE        PIC X(08).
           05  FILLER                   PIC X(20).
