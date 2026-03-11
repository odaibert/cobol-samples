      ******************************************************************
      * PAYRECRD - Payroll Transaction Record Layout
      * Used by Payroll processing system
      * VSAM KSDS - Primary Key: PAY-EMP-ID + PAY-PERIOD-END
      ******************************************************************
       01  PAYROLL-RECORD.
           05  PAY-KEY.
               10  PAY-EMP-ID           PIC X(06).
               10  PAY-PERIOD-END       PIC X(08).
           05  PAY-PERIOD-START         PIC X(08).
           05  PAY-STATUS               PIC X(01).
               88  PAY-PENDING          VALUE 'P'.
               88  PAY-CALCULATED       VALUE 'C'.
               88  PAY-APPROVED         VALUE 'A'.
               88  PAY-PAID             VALUE 'D'.
               88  PAY-VOIDED           VALUE 'V'.
           05  PAY-HOURS-DATA.
               10  PAY-REG-HOURS        PIC S9(03)V99 COMP-3.
               10  PAY-OT-HOURS         PIC S9(03)V99 COMP-3.
               10  PAY-HOLIDAY-HOURS    PIC S9(03)V99 COMP-3.
               10  PAY-SICK-HOURS       PIC S9(03)V99 COMP-3.
               10  PAY-VACATION-HOURS   PIC S9(03)V99 COMP-3.
               10  PAY-PERSONAL-HOURS   PIC S9(03)V99 COMP-3.
           05  PAY-EARNINGS-DATA.
               10  PAY-GROSS-PAY        PIC S9(09)V99 COMP-3.
               10  PAY-REG-PAY          PIC S9(09)V99 COMP-3.
               10  PAY-OT-PAY           PIC S9(09)V99 COMP-3.
               10  PAY-HOLIDAY-PAY      PIC S9(09)V99 COMP-3.
               10  PAY-OTHER-PAY        PIC S9(09)V99 COMP-3.
           05  PAY-TAX-DATA.
               10  PAY-FED-TAX          PIC S9(07)V99 COMP-3.
               10  PAY-STATE-TAX        PIC S9(07)V99 COMP-3.
               10  PAY-LOCAL-TAX        PIC S9(07)V99 COMP-3.
               10  PAY-FICA-SS          PIC S9(07)V99 COMP-3.
               10  PAY-FICA-MED         PIC S9(07)V99 COMP-3.
               10  PAY-TOTAL-TAX        PIC S9(07)V99 COMP-3.
           05  PAY-DEDUCTION-DATA.
               10  PAY-401K-DEDUCT      PIC S9(07)V99 COMP-3.
               10  PAY-HEALTH-DEDUCT    PIC S9(07)V99 COMP-3.
               10  PAY-DENTAL-DEDUCT    PIC S9(07)V99 COMP-3.
               10  PAY-VISION-DEDUCT    PIC S9(07)V99 COMP-3.
               10  PAY-LIFE-INS-DEDUCT  PIC S9(07)V99 COMP-3.
               10  PAY-OTHER-DEDUCT     PIC S9(07)V99 COMP-3.
               10  PAY-TOTAL-DEDUCT     PIC S9(07)V99 COMP-3.
           05  PAY-NET-PAY              PIC S9(09)V99 COMP-3.
           05  PAY-CHECK-DATA.
               10  PAY-CHECK-NUMBER     PIC 9(08).
               10  PAY-CHECK-DATE       PIC X(08).
               10  PAY-DIRECT-DEP       PIC X(01).
                   88  PAY-IS-DD        VALUE 'Y'.
                   88  PAY-NOT-DD       VALUE 'N'.
               10  PAY-BANK-ROUTING     PIC X(09).
               10  PAY-BANK-ACCOUNT     PIC X(17).
           05  PAY-YTD-DATA.
               10  PAY-YTD-GROSS        PIC S9(09)V99 COMP-3.
               10  PAY-YTD-FED-TAX      PIC S9(09)V99 COMP-3.
               10  PAY-YTD-STATE-TAX    PIC S9(09)V99 COMP-3.
               10  PAY-YTD-FICA-SS      PIC S9(09)V99 COMP-3.
               10  PAY-YTD-FICA-MED     PIC S9(09)V99 COMP-3.
               10  PAY-YTD-401K         PIC S9(09)V99 COMP-3.
               10  PAY-YTD-NET          PIC S9(09)V99 COMP-3.
           05  PAY-AUDIT-DATA.
               10  PAY-CREATED-DATE     PIC X(08).
               10  PAY-CREATED-BY       PIC X(08).
               10  PAY-APPROVED-BY      PIC X(08).
               10  PAY-APPROVED-DATE    PIC X(08).
           05  FILLER                   PIC X(30).
