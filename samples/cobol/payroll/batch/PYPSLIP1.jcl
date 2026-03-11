//PYPSLIP1 JOB (ACCT),'PAYSLIP GENERATION',
//             CLASS=A,MSGCLASS=X,MSGLEVEL=(1,1),
//             NOTIFY=&SYSUID
//*
//********************************************************************
//* PYPSLIP1 - PAYSLIP GENERATION JOB
//*
//* STEP 1: GENERATE PAYSLIPS FOR CALCULATED PAYROLL RECORDS
//*         - Reads Payroll Current file for calculated records
//*         - Reads Employee Master for employee details
//*         - Produces formatted payslip output
//*
//* PARAMETERS:
//*   PERIOD   yyyymmdd  - Pay period end date
//*
//* TYPICALLY RUN AFTER PYCALC01 (PAYROLL CALCULATION)
//********************************************************************
//*
//SLIP     EXEC PGM=PYPSLIP1,REGION=0M
//STEPLIB  DD  DSN=HRPAY.COBOL.LOADLIB,DISP=SHR
//*
//* EMPLOYEE MASTER VSAM FILE (INPUT)
//EMPFILE  DD  DSN=HRPAY.EMPLOYEE.MASTER,DISP=SHR
//*
//* PAYROLL CURRENT VSAM FILE (INPUT)
//PAYFILE  DD  DSN=HRPAY.PAYROLL.CURRENT,DISP=SHR
//*
//* PAYSLIP OUTPUT
//SLIPFILE DD  SYSOUT=*,
//             DCB=(RECFM=FBA,LRECL=133,BLKSIZE=1330)
//*
//* PARAMETERS
//PARMFILE DD  *
PERIOD   20240315
/*
//*
//SYSOUT   DD  SYSOUT=*
//SYSUDUMP DD  SYSOUT=*
//
