# COBOL HR & Payroll Sample Programs

Realistic COBOL sample programs for **HR** and **Payroll** systems, targeting **IBM z114** (z/OS) with both **online (CICS)** and **batch (JCL)** processing.

These programs demonstrate typical enterprise mainframe patterns including VSAM file I/O, BMS screen mapping, pseudo-conversational CICS design, batch report generation, and control break processing.

---

## Directory Structure

```
samples/cobol/
├── copybooks/           Shared COBOL copybooks
│   ├── EMPRECRD.cpy     Employee master record layout
│   ├── PAYRECRD.cpy     Payroll transaction record layout
│   ├── DEPTRECRD.cpy    Department master record layout
│   └── ERRMSG.cpy       Common error message definitions
│
├── hr/
│   ├── online/          CICS online programs
│   │   ├── HRINQ000.cbl   Employee Inquiry (CICS)
│   │   ├── HRINQ000.bms   BMS map for inquiry screen
│   │   ├── HRUPD000.cbl   Employee Maintenance - Add/Update/Delete (CICS)
│   │   └── HRUPD000.bms   BMS map for maintenance screen
│   └── batch/           Batch programs with JCL
│       ├── HRRPT001.cbl   Employee Roster Report
│       ├── HRRPT001.jcl   JCL to run roster report
│       ├── HRLOAD01.cbl   Employee Master File Load
│       └── HRLOAD01.jcl   JCL to run master file load
│
├── payroll/
│   ├── online/          CICS online programs
│   │   ├── PYINQ000.cbl   Payroll Inquiry (CICS)
│   │   ├── PYINQ000.bms   BMS map for payroll inquiry screen
│   │   └── PYENT000.cbl   Payroll Time Entry (CICS)
│   └── batch/           Batch programs with JCL
│       ├── PYCALC01.cbl   Payroll Calculation (taxes, deductions)
│       ├── PYCALC01.jcl   JCL to run payroll calculation
│       ├── PYPSLIP1.cbl   Payslip Generation
│       └── PYPSLIP1.jcl   JCL to run payslip generation
│
└── jcl/                 Infrastructure JCL
    ├── DEFVSAM.jcl      VSAM cluster definitions (IDCAMS)
    └── PROCS.jcl        Cataloged procedures (compile/link/BMS)
```

---

## Programs Overview

### HR System - Online (CICS)

| Program | Transaction | Description |
|---------|------------|-------------|
| **HRINQ000** | HINQ | Employee inquiry with browse forward/backward capability. Displays personal info, address, employment details, and compensation. |
| **HRUPD000** | HUPD | Full employee maintenance (Add/Update/Delete/View). Includes field validation, department lookup, and confirmation workflow. |

### HR System - Batch (JCL)

| Program | Description |
|---------|-------------|
| **HRRPT001** | Employee roster report with department control breaks. Supports department filtering via parameter card. Produces formatted report with subtotals and grand totals. |
| **HRLOAD01** | Bulk load/update of employee master from flat file. Supports INSERT, UPDATE, and UPSERT modes. Produces exception report for rejected records. |

### Payroll System - Online (CICS)

| Program | Transaction | Description |
|---------|------------|-------------|
| **PYINQ000** | PINQ | Payroll inquiry showing hours, earnings, taxes, deductions, and net pay for any pay period. Supports navigation between periods. |
| **PYENT000** | PTIM | Time entry for hourly employees. Creates/updates payroll records with hours worked. |

### Payroll System - Batch (JCL)

| Program | Description |
|---------|-------------|
| **PYCALC01** | Payroll calculation engine. Computes gross pay (salaried and hourly), federal tax (progressive brackets), state tax, FICA (SS + Medicare with cap), 401(k), health/dental/vision deductions, and net pay. |
| **PYPSLIP1** | Payslip generation. Produces formatted payslips with earnings breakdown, tax details, deductions, YTD totals, direct deposit info, and net pay. |

---

## VSAM Files

| Dataset Name | Type | Key | Description |
|-------------|------|-----|-------------|
| HRPAY.EMPLOYEE.MASTER | KSDS | EMP-ID (6 bytes) | Employee master records |
| HRPAY.DEPARTMENT.MASTER | KSDS | DEPT-CODE (4 bytes) | Department reference data |
| HRPAY.PAYROLL.CURRENT | KSDS | EMP-ID + PERIOD-END (14 bytes) | Current payroll period records |
| HRPAY.PAYROLL.HISTORY | KSDS | EMP-ID + PERIOD-END (14 bytes) | Historical payroll records |

---

## Build Instructions

### 1. Define VSAM Clusters
```
SUBMIT 'HRPAY.JCL(DEFVSAM)'
```

### 2. Assemble BMS Maps
```
// EXEC BMSASM,MBR=HRINQMP
// EXEC BMSASM,MBR=HRUPDMP
// EXEC BMSASM,MBR=PYINQMP
```

### 3. Compile CICS Programs
```
// EXEC COBCLCI,MBR=HRINQ000
// EXEC COBCLCI,MBR=HRUPD000
// EXEC COBCLCI,MBR=PYINQ000
// EXEC COBCLCI,MBR=PYENT000
```

### 4. Compile Batch Programs
```
// EXEC COBCL,MBR=HRRPT001
// EXEC COBCL,MBR=HRLOAD01
// EXEC COBCL,MBR=PYCALC01
// EXEC COBCL,MBR=PYPSLIP1
```

### 5. Define CICS Resources
```
CEDA DEFINE PROGRAM(HRINQ000) GROUP(HRPAY) LANGUAGE(COBOL)
CEDA DEFINE PROGRAM(HRUPD000) GROUP(HRPAY) LANGUAGE(COBOL)
CEDA DEFINE PROGRAM(PYINQ000) GROUP(HRPAY) LANGUAGE(COBOL)
CEDA DEFINE PROGRAM(PYENT000) GROUP(HRPAY) LANGUAGE(COBOL)
CEDA DEFINE TRANSACTION(HINQ) GROUP(HRPAY) PROGRAM(HRINQ000)
CEDA DEFINE TRANSACTION(HUPD) GROUP(HRPAY) PROGRAM(HRUPD000)
CEDA DEFINE TRANSACTION(PINQ) GROUP(HRPAY) PROGRAM(PYINQ000)
CEDA DEFINE TRANSACTION(PTIM) GROUP(HRPAY) PROGRAM(PYENT000)
CEDA DEFINE FILE(EMPFILE) GROUP(HRPAY) DSNAME(HRPAY.EMPLOYEE.MASTER)
CEDA DEFINE FILE(DPTFILE) GROUP(HRPAY) DSNAME(HRPAY.DEPARTMENT.MASTER)
CEDA DEFINE FILE(PAYFILE) GROUP(HRPAY) DSNAME(HRPAY.PAYROLL.CURRENT)
```

---

## Typical Batch Processing Sequence

1. **HRLOAD01** - Load/update employee master from HR feed
2. **PYENT000** - (Online) Clerks enter time for hourly employees
3. **PYCALC01** - Calculate payroll for all pending records
4. **PYPSLIP1** - Generate payslips
5. **HRRPT001** - Generate employee roster report

---

## Technical Notes

- All programs use **IBM Enterprise COBOL for z/OS** conventions
- CICS programs use **pseudo-conversational** design with COMMAREA
- Batch programs use standard **QSAM** and **VSAM** file I/O
- JCL follows **MVS/JES2** conventions
- Copybooks use **COMP-3** (packed decimal) for monetary fields
- Tax calculations use **2024 federal tax brackets** (simplified)
- FICA Social Security has a **$168,600 annual cap**
