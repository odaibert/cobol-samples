//DEFVSAM  JOB (ACCT),'DEFINE VSAM CLUSTERS',
//             CLASS=A,MSGCLASS=X,MSGLEVEL=(1,1),
//             NOTIFY=&SYSUID
//*
//********************************************************************
//* DEFVSAM - Define VSAM clusters for HR/Payroll system
//*           Run once to create all required VSAM files
//********************************************************************
//*
//*------------------------------------------------------------------
//* STEP 1: DELETE EXISTING CLUSTERS (IGNORE IF NOT FOUND)
//*------------------------------------------------------------------
//DELCLST  EXEC PGM=IDCAMS
//SYSPRINT DD  SYSOUT=*
//SYSIN    DD  *
  DELETE HRPAY.EMPLOYEE.MASTER -
         CLUSTER -
         PURGE
  IF LASTCC = 8 THEN -
     SET MAXCC = 0
  DELETE HRPAY.DEPARTMENT.MASTER -
         CLUSTER -
         PURGE
  IF LASTCC = 8 THEN -
     SET MAXCC = 0
  DELETE HRPAY.PAYROLL.HISTORY -
         CLUSTER -
         PURGE
  IF LASTCC = 8 THEN -
     SET MAXCC = 0
  DELETE HRPAY.PAYROLL.CURRENT -
         CLUSTER -
         PURGE
  IF LASTCC = 8 THEN -
     SET MAXCC = 0
/*
//*
//*------------------------------------------------------------------
//* STEP 2: DEFINE EMPLOYEE MASTER KSDS
//*         Key: Employee ID (6 bytes, offset 0)
//*         Record size: 500 bytes
//*------------------------------------------------------------------
//DEFEMPL  EXEC PGM=IDCAMS
//SYSPRINT DD  SYSOUT=*
//SYSIN    DD  *
  DEFINE CLUSTER ( -
         NAME(HRPAY.EMPLOYEE.MASTER) -
         INDEXED -
         RECORDSIZE(500 500) -
         KEYS(6 0) -
         FREESPACE(20 10) -
         SHAREOPTIONS(2 3) -
         SPEED -
         VOLUMES(VOL001) -
         CYLINDERS(50 10) -
         ) -
         DATA ( -
           NAME(HRPAY.EMPLOYEE.MASTER.DATA) -
           CISZ(4096) -
         ) -
         INDEX ( -
           NAME(HRPAY.EMPLOYEE.MASTER.INDEX) -
           CISZ(2048) -
         )
  DEFINE AIX ( -
         NAME(HRPAY.EMPLOYEE.MASTER.DEPTAIX) -
         RELATE(HRPAY.EMPLOYEE.MASTER) -
         KEYS(4 52) -
         RECORDSIZE(56 56) -
         UNIQUEKEY -
         UPGRADE -
         SHAREOPTIONS(2 3) -
         CYLINDERS(5 2) -
         )
  DEFINE PATH ( -
         NAME(HRPAY.EMPLOYEE.MASTER.DEPTPATH) -
         PATHENTRY(HRPAY.EMPLOYEE.MASTER.DEPTAIX) -
         )
/*
//*
//*------------------------------------------------------------------
//* STEP 3: DEFINE DEPARTMENT MASTER KSDS
//*         Key: Department Code (4 bytes, offset 0)
//*         Record size: 120 bytes
//*------------------------------------------------------------------
//DEFDEPT  EXEC PGM=IDCAMS
//SYSPRINT DD  SYSOUT=*
//SYSIN    DD  *
  DEFINE CLUSTER ( -
         NAME(HRPAY.DEPARTMENT.MASTER) -
         INDEXED -
         RECORDSIZE(120 120) -
         KEYS(4 0) -
         FREESPACE(20 10) -
         SHAREOPTIONS(2 3) -
         SPEED -
         VOLUMES(VOL001) -
         CYLINDERS(5 2) -
         ) -
         DATA ( -
           NAME(HRPAY.DEPARTMENT.MASTER.DATA) -
           CISZ(4096) -
         ) -
         INDEX ( -
           NAME(HRPAY.DEPARTMENT.MASTER.INDEX) -
           CISZ(2048) -
         )
/*
//*
//*------------------------------------------------------------------
//* STEP 4: DEFINE PAYROLL CURRENT PERIOD KSDS
//*         Key: EMP-ID + PERIOD-END (14 bytes, offset 0)
//*         Record size: 400 bytes
//*------------------------------------------------------------------
//DEFPAYC  EXEC PGM=IDCAMS
//SYSPRINT DD  SYSOUT=*
//SYSIN    DD  *
  DEFINE CLUSTER ( -
         NAME(HRPAY.PAYROLL.CURRENT) -
         INDEXED -
         RECORDSIZE(400 400) -
         KEYS(14 0) -
         FREESPACE(20 10) -
         SHAREOPTIONS(2 3) -
         SPEED -
         VOLUMES(VOL001) -
         CYLINDERS(20 5) -
         ) -
         DATA ( -
           NAME(HRPAY.PAYROLL.CURRENT.DATA) -
           CISZ(4096) -
         ) -
         INDEX ( -
           NAME(HRPAY.PAYROLL.CURRENT.INDEX) -
           CISZ(2048) -
         )
/*
//*
//*------------------------------------------------------------------
//* STEP 5: DEFINE PAYROLL HISTORY KSDS
//*         Key: EMP-ID + PERIOD-END (14 bytes, offset 0)
//*         Record size: 400 bytes
//*------------------------------------------------------------------
//DEFPAYH  EXEC PGM=IDCAMS
//SYSPRINT DD  SYSOUT=*
//SYSIN    DD  *
  DEFINE CLUSTER ( -
         NAME(HRPAY.PAYROLL.HISTORY) -
         INDEXED -
         RECORDSIZE(400 400) -
         KEYS(14 0) -
         FREESPACE(10 5) -
         SHAREOPTIONS(2 3) -
         SPEED -
         VOLUMES(VOL001) -
         CYLINDERS(100 20) -
         ) -
         DATA ( -
           NAME(HRPAY.PAYROLL.HISTORY.DATA) -
           CISZ(4096) -
         ) -
         INDEX ( -
           NAME(HRPAY.PAYROLL.HISTORY.INDEX) -
           CISZ(2048) -
         )
/*
//
