      ******************************************************************
      * EMPRECRD - Employee Master Record Layout
      * Used by HR and Payroll systems
      * VSAM KSDS - Primary Key: EMP-ID
      ******************************************************************
       01  EMPLOYEE-RECORD.
           05  EMP-ID                    PIC X(06).
           05  EMP-PERSONAL-DATA.
               10  EMP-LAST-NAME        PIC X(25).
               10  EMP-FIRST-NAME       PIC X(20).
               10  EMP-MIDDLE-INIT      PIC X(01).
               10  EMP-SSN              PIC X(09).
               10  EMP-DATE-OF-BIRTH    PIC X(08).
               10  EMP-GENDER           PIC X(01).
                   88  EMP-MALE         VALUE 'M'.
                   88  EMP-FEMALE        VALUE 'F'.
               10  EMP-MARITAL-STATUS   PIC X(01).
                   88  EMP-SINGLE       VALUE 'S'.
                   88  EMP-MARRIED      VALUE 'M'.
                   88  EMP-DIVORCED     VALUE 'D'.
                   88  EMP-WIDOWED      VALUE 'W'.
           05  EMP-ADDRESS-DATA.
               10  EMP-STREET-ADDR-1    PIC X(30).
               10  EMP-STREET-ADDR-2    PIC X(30).
               10  EMP-CITY             PIC X(20).
               10  EMP-STATE            PIC X(02).
               10  EMP-ZIP-CODE         PIC X(10).
               10  EMP-PHONE-HOME       PIC X(10).
               10  EMP-PHONE-CELL       PIC X(10).
               10  EMP-EMAIL            PIC X(40).
           05  EMP-EMPLOYMENT-DATA.
               10  EMP-DEPT-CODE        PIC X(04).
               10  EMP-JOB-TITLE        PIC X(30).
               10  EMP-JOB-GRADE        PIC X(02).
               10  EMP-HIRE-DATE        PIC X(08).
               10  EMP-TERM-DATE        PIC X(08).
               10  EMP-STATUS           PIC X(01).
                   88  EMP-ACTIVE       VALUE 'A'.
                   88  EMP-INACTIVE     VALUE 'I'.
                   88  EMP-TERMINATED   VALUE 'T'.
                   88  EMP-ON-LEAVE     VALUE 'L'.
               10  EMP-SUPERVISOR-ID    PIC X(06).
               10  EMP-LOCATION-CODE    PIC X(04).
           05  EMP-COMPENSATION-DATA.
               10  EMP-PAY-TYPE         PIC X(01).
                   88  EMP-SALARIED     VALUE 'S'.
                   88  EMP-HOURLY       VALUE 'H'.
               10  EMP-ANNUAL-SALARY    PIC S9(09)V99 COMP-3.
               10  EMP-HOURLY-RATE      PIC S9(05)V99 COMP-3.
               10  EMP-PAY-FREQUENCY    PIC X(01).
                   88  EMP-WEEKLY       VALUE 'W'.
                   88  EMP-BIWEEKLY     VALUE 'B'.
                   88  EMP-MONTHLY      VALUE 'M'.
           05  EMP-DEDUCTION-DATA.
               10  EMP-FED-EXEMPTIONS   PIC 9(02).
               10  EMP-STATE-EXEMPTIONS PIC 9(02).
               10  EMP-401K-PCT         PIC 9(02)V99.
               10  EMP-HEALTH-PLAN      PIC X(02).
                   88  EMP-NO-HEALTH    VALUE '00'.
                   88  EMP-SINGLE-PLAN  VALUE '01'.
                   88  EMP-FAMILY-PLAN  VALUE '02'.
               10  EMP-DENTAL-PLAN      PIC X(01).
                   88  EMP-NO-DENTAL    VALUE '0'.
                   88  EMP-HAS-DENTAL   VALUE '1'.
               10  EMP-VISION-PLAN      PIC X(01).
                   88  EMP-NO-VISION    VALUE '0'.
                   88  EMP-HAS-VISION   VALUE '1'.
           05  EMP-AUDIT-DATA.
               10  EMP-CREATED-DATE     PIC X(08).
               10  EMP-CREATED-BY       PIC X(08).
               10  EMP-UPDATED-DATE     PIC X(08).
               10  EMP-UPDATED-BY       PIC X(08).
           05  FILLER                   PIC X(50).
