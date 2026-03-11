//HRLOAD01 JOB (ACCT),'HR EMPLOYEE LOAD',
//             CLASS=A,MSGCLASS=X,MSGLEVEL=(1,1),
//             NOTIFY=&SYSUID
//*
//********************************************************************
//* HRLOAD01 - LOAD EMPLOYEE MASTER FROM FLAT FILE
//*
//* STEP 1: SORT INPUT FILE BY EMPLOYEE ID
//* STEP 2: LOAD/UPDATE EMPLOYEE MASTER VSAM KSDS
//*
//* PARM OPTIONS:
//*   MODE I  - Insert only (default)
//*   MODE U  - Update only
//*   MODE B  - Both insert and update (upsert)
//********************************************************************
//*
//*------------------------------------------------------------------
//* STEP 1: SORT INPUT BY EMPLOYEE ID
//*------------------------------------------------------------------
//SORT     EXEC PGM=SORT,REGION=0M
//SORTIN   DD  DSN=HRPAY.EMPLOYEE.INPUT,DISP=SHR
//SORTOUT  DD  DSN=&&SORTED,DISP=(,PASS),
//             UNIT=SYSDA,SPACE=(CYL,(10,5)),
//             DCB=(RECFM=FB,LRECL=500,BLKSIZE=5000)
//SYSOUT   DD  SYSOUT=*
//SYSIN    DD  *
  SORT FIELDS=(1,6,CH,A)
/*
//*
//*------------------------------------------------------------------
//* STEP 2: LOAD EMPLOYEE RECORDS INTO VSAM
//*------------------------------------------------------------------
//LOAD     EXEC PGM=HRLOAD01,REGION=0M,COND=(4,LT,SORT)
//STEPLIB  DD  DSN=HRPAY.COBOL.LOADLIB,DISP=SHR
//*
//* EMPLOYEE MASTER VSAM FILE (I-O)
//EMPFILE  DD  DSN=HRPAY.EMPLOYEE.MASTER,DISP=SHR
//*
//* SORTED INPUT FILE
//INFILE   DD  DSN=&&SORTED,DISP=(OLD,DELETE)
//*
//* EXCEPTION REPORT OUTPUT
//RPTFILE  DD  SYSOUT=*,
//             DCB=(RECFM=FBA,LRECL=133,BLKSIZE=1330)
//*
//* PARAMETER FILE - LOAD MODE
//PARMFILE DD  *
MODE    B
/*
//*
//SYSOUT   DD  SYSOUT=*
//SYSUDUMP DD  SYSOUT=*
//
