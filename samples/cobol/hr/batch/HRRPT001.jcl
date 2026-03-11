//HRRPT001 JOB (ACCT),'HR EMPLOYEE REPORT',
//             CLASS=A,MSGCLASS=X,MSGLEVEL=(1,1),
//             NOTIFY=&SYSUID
//*
//********************************************************************
//* HRRPT001 - EMPLOYEE ROSTER REPORT
//*
//* STEP 1: RUN EMPLOYEE ROSTER REPORT PROGRAM
//*         - Reads Employee Master VSAM KSDS
//*         - Reads Department Master VSAM KSDS
//*         - Produces formatted report with dept control breaks
//*         - Optional department filter via PARMFILE
//*
//* PARM OPTIONS:
//*   DEPT xxxx  - Filter by department code (e.g., DEPT HR01)
//*   (blank)    - Report all departments
//********************************************************************
//*
//REPORT   EXEC PGM=HRRPT001,REGION=0M
//STEPLIB  DD  DSN=HRPAY.COBOL.LOADLIB,DISP=SHR
//*
//* EMPLOYEE MASTER VSAM FILE (INPUT)
//EMPFILE  DD  DSN=HRPAY.EMPLOYEE.MASTER,DISP=SHR
//*
//* DEPARTMENT MASTER VSAM FILE (INPUT)
//DPTFILE  DD  DSN=HRPAY.DEPARTMENT.MASTER,DISP=SHR
//*
//* REPORT OUTPUT
//RPTFILE  DD  SYSOUT=*,
//             DCB=(RECFM=FBA,LRECL=133,BLKSIZE=1330)
//*
//* PARAMETER FILE (OPTIONAL DEPT FILTER)
//PARMFILE DD  *
DEPT HR01
/*
//*
//SYSOUT   DD  SYSOUT=*
//SYSUDUMP DD  SYSOUT=*
//
