//PYCALC01 JOB (ACCT),'PAYROLL CALCULATION',
//             CLASS=A,MSGCLASS=X,MSGLEVEL=(1,1),
//             NOTIFY=&SYSUID
//*
//********************************************************************
//* PYCALC01 - PAYROLL CALCULATION JOB
//*
//* STEP 1: CALCULATE PAY FOR ALL PENDING PAYROLL RECORDS
//*         - Reads Employee Master for compensation info
//*         - Calculates gross pay, taxes, deductions, net pay
//*         - Updates Payroll Current file with calculated values
//*         - Produces calculation summary report
//*
//* PARAMETERS:
//*   PERIOD   yyyymmdd  - Pay period end date
//*   CHKDATE  yyyymmdd  - Check date
//*   CHKSEQ   nnnnnnnn  - Starting check sequence number
//********************************************************************
//*
//CALC     EXEC PGM=PYCALC01,REGION=0M
//STEPLIB  DD  DSN=HRPAY.COBOL.LOADLIB,DISP=SHR
//*
//* EMPLOYEE MASTER VSAM FILE (INPUT)
//EMPFILE  DD  DSN=HRPAY.EMPLOYEE.MASTER,DISP=SHR
//*
//* PAYROLL CURRENT VSAM FILE (I-O)
//PAYFILE  DD  DSN=HRPAY.PAYROLL.CURRENT,DISP=SHR
//*
//* CALCULATION SUMMARY REPORT
//RPTFILE  DD  SYSOUT=*,
//             DCB=(RECFM=FBA,LRECL=133,BLKSIZE=1330)
//*
//* PARAMETERS
//PARMFILE DD  *
PERIOD   20240315
CHKDATE  20240322
CHKSEQ   10000000
/*
//*
//SYSOUT   DD  SYSOUT=*
//SYSUDUMP DD  SYSOUT=*
//
