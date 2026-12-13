       IDENTIFICATION DIVISION.
       PROGRAM-ID. PAYROLL-SYSTEM.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT INFILE ASSIGN TO "DOMINGO5.DAT"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT OUTFILE ASSIGN TO "DOMINGO5.OUT"
               ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.

       FD  INFILE.
       01  IN-REC.
           05 EMPLOYEE-ID         PIC X(5).
           05 EMPLOYEE-NAME       PIC X(25).
           05 DEPARTMENT          PIC X(15).
           05 POSITION-TITLE      PIC X(20).
           05 MONTHLY-SALARY      PIC 9(6)V99.
           05 DAYS-WORKED         PIC 99.
           05 OVERTIME-HOURS      PIC 999.
           05 TRANSPORT-ALLOW     PIC 9(5)V99.
           05 MEAL-ALLOW          PIC 9(5)V99.
           05 OTHER-ALLOW         PIC 9(5)V99.
           05 LOAN-DEDUCTION      PIC 9(5)V99.
           05 OTHER-DEDUCTION     PIC 9(5)V99.

       FD  OUTFILE.
       01  OUT-LINE-REC.
           05 LINE-TEXT           PIC X(50).
           05 FILLER              PIC X(30).
       01  OUT-TXT-REC.
           05 TXT-TEXT            PIC X(60).
           05 FILLER              PIC X(20).
       01  OUT-BLANK-REC          PIC X(80).
       01  OUT-TXTVAL-REC.
           05 TV-LABEL            PIC X(14).
           05 TV-SEP              PIC X(2).
           05 TV-VALUE            PIC X(30).
           05 FILLER              PIC X(34).
       01  OUT-AMT-REC.
           05 AMT-LABEL           PIC X(21).
           05 AMT-SEP             PIC X(2).
           05 AMT-VALUE           PIC Z,ZZZ,ZZ9.99.
           05 FILLER              PIC X(45).
       01  OUT-NUM-REC.
           05 NUM-LABEL           PIC X(21).
           05 NUM-SEP             PIC X(2).
           05 NUM-VALUE           PIC ZZZZZZZZZZZ9.
           05 FILLER              PIC X(45).
       01  OUT-CON-HDG-1.
           05 FILLER              PIC X(26).
           05 CON-HDG-1-TEXT      PIC X(11).
           05 FILLER              PIC X(43).
       01  OUT-CON-HDG-2.
           05 FILLER              PIC X(15).
           05 CON-HDG-2-TEXT      PIC X(35).
           05 FILLER              PIC X(30).
       01  OUT-CON-HDG-3.
           05 FILLER              PIC X(11).
           05 CON-HDG-3-TEXT      PIC X(40).
           05 FILLER              PIC X(29).
       01  OUT-CON-COL-HDG.
           05 H-ID                PIC X(14).
           05 H-NAME              PIC X(20).
           05 H-GROSS             PIC X(14).
           05 H-DED               PIC X(14).
           05 H-NET               PIC X(14).
           05 FILLER              PIC X(4).
       01  OUT-CON-REC.
           05 CN-ID               PIC X(14).
           05 CN-NAME             PIC X(20).
           05 FILLER              PIC X(2).
           05 CN-GROSS            PIC Z,ZZZ,ZZ9.99.
           05 FILLER              PIC X(2).
           05 CN-DED              PIC Z,ZZZ,ZZ9.99.
           05 FILLER              PIC X(2).
           05 CN-NET              PIC Z,ZZZ,ZZ9.99.
           05 FILLER              PIC X(4).
       01  OUT-CON-TOT-REC.
           05 CT-LABEL            PIC X(34).
           05 FILLER              PIC X(2).
           05 CT-GROSS            PIC Z,ZZZ,ZZ9.99.
           05 FILLER              PIC X(2).
           05 CT-DED              PIC Z,ZZZ,ZZ9.99.
           05 FILLER              PIC X(2).
           05 CT-NET              PIC Z,ZZZ,ZZ9.99.
           05 FILLER              PIC X(4).
       01  OUT-SUM-AMT-REC.
           05 SA-LABEL            PIC X(30).
           05 SA-SEP              PIC X(2).
           05 SA-AMOUNT           PIC Z,ZZZ,ZZ9.99.
           05 FILLER              PIC X(36).
       01  OUT-SUM-NUM-REC.
           05 SN-LABEL            PIC X(30).
           05 SN-SEP              PIC X(2).
           05 SN-NUMBER           PIC ZZZZZZZZZZZ9.
           05 FILLER              PIC X(36).

       WORKING-STORAGE SECTION.
       01  EOF-SW                 PIC X VALUE "N".
       01  SUB                    PIC 99 VALUE ZERO.
       01  EMP-COUNT              PIC 99 VALUE ZERO.

       01  WORKING-DAYS           PIC 99 VALUE 22.
       01  OT-FACTOR              PIC 9V99 VALUE 1.25.
       01  SSS-RATE               PIC V999 VALUE .045.
       01  PHIC-RATE              PIC V999 VALUE .025.
       01  PAGIBIG-RATE           PIC V999 VALUE .020.
       01  TAX-RATE               PIC V99 VALUE ZERO.

      * RATES KEEP 4 DECIMALS SO OVERTIME PAY IS NOT ROUNDED TOO EARLY
       01  DAILY-RATE             PIC 9(6)V9(4).
       01  HOURLY-RATE            PIC 9(6)V9(4).
       01  OT-RATE                PIC 9(6)V9(4).
       01  OT-RATE-SHOWN          PIC 9(6)V99.
       01  DAYS-ABSENT            PIC 99.
       01  ABSENCE-DED            PIC 9(6)V99.
       01  EARNED-BASIC           PIC 9(6)V99.
       01  OT-PAY                 PIC 9(6)V99.
       01  TOTAL-ALLOW            PIC 9(6)V99.
       01  GROSS-PAY              PIC 9(7)V99.
       01  SSS-DED                PIC 9(6)V99.
       01  PHIC-DED               PIC 9(6)V99.
       01  PAGIBIG-DED            PIC 9(6)V99.
       01  MANDATORY-DED          PIC 9(6)V99.
       01  TAXABLE-INCOME         PIC 9(7)V99.
       01  WITHHOLDING-TAX        PIC 9(6)V99.
       01  OTHER-DED-TOTAL        PIC 9(6)V99.
       01  TOTAL-DED              PIC 9(7)V99.
       01  NET-PAY                PIC 9(7)V99.

       01  EMP-TABLE.
           05 EMP-ENTRY OCCURS 50 TIMES.
              10 ER-ID            PIC X(5).
              10 ER-NAME          PIC X(25).
              10 ER-GROSS         PIC 9(7)V99.
              10 ER-DED           PIC 9(7)V99.
              10 ER-NET           PIC 9(7)V99.

       01  TOT-GROSS              PIC 9(8)V99 VALUE ZERO.
       01  TOT-DED                PIC 9(8)V99 VALUE ZERO.
       01  TOT-NET                PIC 9(8)V99 VALUE ZERO.
       01  TOT-EARNED             PIC 9(8)V99 VALUE ZERO.
       01  TOT-OT                 PIC 9(8)V99 VALUE ZERO.
       01  TOT-ALLOW              PIC 9(8)V99 VALUE ZERO.
       01  TOT-MANDATORY          PIC 9(8)V99 VALUE ZERO.
       01  TOT-TAX                PIC 9(8)V99 VALUE ZERO.
       01  AVG-NET                PIC 9(8)V99 VALUE ZERO.

       PROCEDURE DIVISION.

       MAIN-RTN.
           PERFORM INIT-RTN
           PERFORM PROC-RTN UNTIL EOF-SW = "Y"
           PERFORM FIN-RTN
           STOP RUN.

       INIT-RTN.
           OPEN INPUT INFILE
           OPEN OUTPUT OUTFILE

           READ INFILE
               AT END
                   MOVE "Y" TO EOF-SW
           END-READ.

       PROC-RTN.
           PERFORM EARNINGS-RTN
           PERFORM DEDUCTIONS-RTN
           PERFORM TAX-RTN
           COMPUTE NET-PAY = GROSS-PAY - TOTAL-DED
           PERFORM SAVE-RTN
           PERFORM HDG-RTN
           PERFORM SALARY-RTN
           PERFORM OT-ALLOW-RTN
           PERFORM DEDUCT-PRINT-RTN

           READ INFILE
               AT END
                   MOVE "Y" TO EOF-SW
           END-READ.

      *----------------------------------------------------------------
      * COMPUTATIONS
      *----------------------------------------------------------------
       EARNINGS-RTN.
           COMPUTE DAILY-RATE = MONTHLY-SALARY / WORKING-DAYS
           COMPUTE HOURLY-RATE = DAILY-RATE / 8
           COMPUTE DAYS-ABSENT = WORKING-DAYS - DAYS-WORKED
      *    ABSENCE DEDUCTION IS FOR DISPLAY ONLY
           COMPUTE ABSENCE-DED ROUNDED = DAYS-ABSENT * DAILY-RATE
           COMPUTE EARNED-BASIC ROUNDED = DAYS-WORKED * DAILY-RATE
           COMPUTE OT-RATE = HOURLY-RATE * OT-FACTOR
           COMPUTE OT-RATE-SHOWN ROUNDED = OT-RATE
           COMPUTE OT-PAY ROUNDED = OVERTIME-HOURS * OT-RATE
           COMPUTE TOTAL-ALLOW =
               TRANSPORT-ALLOW + MEAL-ALLOW + OTHER-ALLOW
           COMPUTE GROSS-PAY = EARNED-BASIC + OT-PAY + TOTAL-ALLOW.

       DEDUCTIONS-RTN.
           COMPUTE SSS-DED ROUNDED = EARNED-BASIC * SSS-RATE
           COMPUTE PHIC-DED ROUNDED = EARNED-BASIC * PHIC-RATE
           COMPUTE PAGIBIG-DED ROUNDED = EARNED-BASIC * PAGIBIG-RATE
           COMPUTE MANDATORY-DED = SSS-DED + PHIC-DED + PAGIBIG-DED
           COMPUTE TAXABLE-INCOME = GROSS-PAY - MANDATORY-DED.

       TAX-RTN.
      *    FLAT RATE ON THE WHOLE TAXABLE INCOME (NOT PROGRESSIVE)
           EVALUATE TRUE
               WHEN TAXABLE-INCOME <= 20000.00
                   MOVE .00 TO TAX-RATE
               WHEN TAXABLE-INCOME <= 30000.00
                   MOVE .05 TO TAX-RATE
               WHEN TAXABLE-INCOME <= 50000.00
                   MOVE .10 TO TAX-RATE
               WHEN TAXABLE-INCOME <= 80000.00
                   MOVE .15 TO TAX-RATE
               WHEN OTHER
                   MOVE .20 TO TAX-RATE
           END-EVALUATE

           COMPUTE WITHHOLDING-TAX ROUNDED =
               TAXABLE-INCOME * TAX-RATE
           COMPUTE OTHER-DED-TOTAL =
               LOAN-DEDUCTION + OTHER-DEDUCTION
           COMPUTE TOTAL-DED =
               MANDATORY-DED + WITHHOLDING-TAX + OTHER-DED-TOTAL.

      * KEEP ONE ROW PER EMPLOYEE FOR THE CONSOLIDATED REPORT
       SAVE-RTN.
           ADD 1 TO EMP-COUNT
           MOVE EMPLOYEE-ID TO ER-ID (EMP-COUNT)
           MOVE EMPLOYEE-NAME TO ER-NAME (EMP-COUNT)
           MOVE GROSS-PAY TO ER-GROSS (EMP-COUNT)
           MOVE TOTAL-DED TO ER-DED (EMP-COUNT)
           MOVE NET-PAY TO ER-NET (EMP-COUNT)

           ADD GROSS-PAY TO TOT-GROSS
           ADD TOTAL-DED TO TOT-DED
           ADD NET-PAY TO TOT-NET
           ADD EARNED-BASIC TO TOT-EARNED
           ADD OT-PAY TO TOT-OT
           ADD TOTAL-ALLOW TO TOT-ALLOW
           ADD MANDATORY-DED TO TOT-MANDATORY
           ADD WITHHOLDING-TAX TO TOT-TAX.

      *----------------------------------------------------------------
      * PAYSLIP
      *----------------------------------------------------------------
       HDG-RTN.
           MOVE SPACES TO OUT-BLANK-REC
           WRITE OUT-BLANK-REC

           PERFORM EQUAL-RTN
           MOVE SPACES TO OUT-TXT-REC
           MOVE "   ABC COMPANY MONTHLY PAYROLL STATEMENT"
             TO TXT-TEXT
           WRITE OUT-TXT-REC
           PERFORM EQUAL-RTN

           MOVE SPACES TO OUT-TXTVAL-REC
           MOVE "EMPLOYEE ID" TO TV-LABEL
           MOVE EMPLOYEE-ID TO TV-VALUE
           PERFORM WRITE-TV-RTN

           MOVE SPACES TO OUT-TXTVAL-REC
           MOVE "EMPLOYEE NAME" TO TV-LABEL
           MOVE EMPLOYEE-NAME TO TV-VALUE
           PERFORM WRITE-TV-RTN

           MOVE SPACES TO OUT-TXTVAL-REC
           MOVE "DEPARTMENT" TO TV-LABEL
           MOVE DEPARTMENT TO TV-VALUE
           PERFORM WRITE-TV-RTN

           MOVE SPACES TO OUT-TXTVAL-REC
           MOVE "POSITION" TO TV-LABEL
           MOVE POSITION-TITLE TO TV-VALUE
           PERFORM WRITE-TV-RTN.

       SALARY-RTN.
           PERFORM DASH-RTN
           MOVE SPACES TO OUT-TXT-REC
           MOVE "SALARY AND ATTENDANCE" TO TXT-TEXT
           WRITE OUT-TXT-REC
           PERFORM DASH-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Monthly Salary" TO AMT-LABEL
           MOVE MONTHLY-SALARY TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Daily Rate" TO AMT-LABEL
           MOVE DAILY-RATE TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Hourly Rate" TO AMT-LABEL
           MOVE HOURLY-RATE TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-NUM-REC
           MOVE "Regular Working Days" TO NUM-LABEL
           MOVE WORKING-DAYS TO NUM-VALUE
           PERFORM WRITE-NUM-RTN

           MOVE SPACES TO OUT-NUM-REC
           MOVE "Days Worked" TO NUM-LABEL
           MOVE DAYS-WORKED TO NUM-VALUE
           PERFORM WRITE-NUM-RTN

           MOVE SPACES TO OUT-NUM-REC
           MOVE "Days Absent" TO NUM-LABEL
           MOVE DAYS-ABSENT TO NUM-VALUE
           PERFORM WRITE-NUM-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Absence Deduction" TO AMT-LABEL
           MOVE ABSENCE-DED TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Earned Basic Salary" TO AMT-LABEL
           MOVE EARNED-BASIC TO AMT-VALUE
           PERFORM WRITE-AMT-RTN.

       OT-ALLOW-RTN.
           PERFORM DASH-RTN
           MOVE SPACES TO OUT-TXT-REC
           MOVE "OVERTIME AND ALLOWANCES" TO TXT-TEXT
           WRITE OUT-TXT-REC
           PERFORM DASH-RTN

           MOVE SPACES TO OUT-NUM-REC
           MOVE "Overtime Hours" TO NUM-LABEL
           MOVE OVERTIME-HOURS TO NUM-VALUE
           PERFORM WRITE-NUM-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Overtime Rate" TO AMT-LABEL
           MOVE OT-RATE-SHOWN TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Overtime Pay" TO AMT-LABEL
           MOVE OT-PAY TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Transportation Allow." TO AMT-LABEL
           MOVE TRANSPORT-ALLOW TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Meal Allowance" TO AMT-LABEL
           MOVE MEAL-ALLOW TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Other Allowance" TO AMT-LABEL
           MOVE OTHER-ALLOW TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Total Allowances" TO AMT-LABEL
           MOVE TOTAL-ALLOW TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-BLANK-REC
           WRITE OUT-BLANK-REC

           MOVE SPACES TO OUT-AMT-REC
           MOVE "GROSS PAY" TO AMT-LABEL
           MOVE GROSS-PAY TO AMT-VALUE
           PERFORM WRITE-AMT-RTN.

       DEDUCT-PRINT-RTN.
           PERFORM DASH-RTN
           MOVE SPACES TO OUT-TXT-REC
           MOVE "DEDUCTIONS" TO TXT-TEXT
           WRITE OUT-TXT-REC
           PERFORM DASH-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "SSS Contribution" TO AMT-LABEL
           MOVE SSS-DED TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "PhilHealth Contrib." TO AMT-LABEL
           MOVE PHIC-DED TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Pag-IBIG Contrib." TO AMT-LABEL
           MOVE PAGIBIG-DED TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Mandatory Contrib." TO AMT-LABEL
           MOVE MANDATORY-DED TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Taxable Income" TO AMT-LABEL
           MOVE TAXABLE-INCOME TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Withholding Tax" TO AMT-LABEL
           MOVE WITHHOLDING-TAX TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Loan Deduction" TO AMT-LABEL
           MOVE LOAN-DEDUCTION TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Other Deduction" TO AMT-LABEL
           MOVE OTHER-DEDUCTION TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "Total Other Ded." TO AMT-LABEL
           MOVE OTHER-DED-TOTAL TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-BLANK-REC
           WRITE OUT-BLANK-REC

           MOVE SPACES TO OUT-AMT-REC
           MOVE "TOTAL DEDUCTIONS" TO AMT-LABEL
           MOVE TOTAL-DED TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           PERFORM DASH-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "NET PAY" TO AMT-LABEL
           MOVE NET-PAY TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           PERFORM EQUAL-RTN.

      *----------------------------------------------------------------
      * CONSOLIDATED REPORT (PRINTED ONCE AT THE END)
      *----------------------------------------------------------------
       CONSOLIDATED-RTN.
           MOVE SPACES TO OUT-BLANK-REC
           WRITE OUT-BLANK-REC
           WRITE OUT-BLANK-REC

           MOVE SPACES TO OUT-CON-HDG-1
           MOVE "ABC COMPANY" TO CON-HDG-1-TEXT
           WRITE OUT-CON-HDG-1

           MOVE SPACES TO OUT-CON-HDG-2
           MOVE "CONSOLIDATED MONTHLY PAYROLL REPORT"
             TO CON-HDG-2-TEXT
           WRITE OUT-CON-HDG-2

           MOVE SPACES TO OUT-CON-HDG-3
           MOVE "All monetary amounts in Philippine pesos"
             TO CON-HDG-3-TEXT
           WRITE OUT-CON-HDG-3

           MOVE SPACES TO OUT-BLANK-REC
           WRITE OUT-BLANK-REC

           MOVE SPACES TO OUT-CON-COL-HDG
           MOVE "Employee ID" TO H-ID
           MOVE "Employee Name" TO H-NAME
           MOVE "     Gross Pay" TO H-GROSS
           MOVE "    Deductions" TO H-DED
           MOVE "       Net Pay" TO H-NET
           WRITE OUT-CON-COL-HDG

           PERFORM CON-LINE-RTN VARYING SUB FROM 1 BY 1
               UNTIL SUB > EMP-COUNT

           MOVE SPACES TO OUT-CON-TOT-REC
           MOVE "TOTAL" TO CT-LABEL
           MOVE TOT-GROSS TO CT-GROSS
           MOVE TOT-DED TO CT-DED
           MOVE TOT-NET TO CT-NET
           WRITE OUT-CON-TOT-REC

           PERFORM SUMMARY-RTN.

       CON-LINE-RTN.
           MOVE SPACES TO OUT-CON-REC
           MOVE ER-ID (SUB) TO CN-ID
           MOVE ER-NAME (SUB) TO CN-NAME
           MOVE ER-GROSS (SUB) TO CN-GROSS
           MOVE ER-DED (SUB) TO CN-DED
           MOVE ER-NET (SUB) TO CN-NET
           WRITE OUT-CON-REC.

       SUMMARY-RTN.
           MOVE SPACES TO OUT-BLANK-REC
           WRITE OUT-BLANK-REC

           MOVE SPACES TO OUT-TXT-REC
           MOVE "SUMMARY" TO TXT-TEXT
           WRITE OUT-TXT-REC

           MOVE SPACES TO OUT-SUM-NUM-REC
           MOVE "Total Employees Processed" TO SN-LABEL
           MOVE EMP-COUNT TO SN-NUMBER
           MOVE ": " TO SN-SEP
           WRITE OUT-SUM-NUM-REC

           MOVE SPACES TO OUT-SUM-AMT-REC
           MOVE "Total Earned Basic Salary" TO SA-LABEL
           MOVE TOT-EARNED TO SA-AMOUNT
           PERFORM WRITE-SUM-RTN

           MOVE SPACES TO OUT-SUM-AMT-REC
           MOVE "Total Overtime Pay" TO SA-LABEL
           MOVE TOT-OT TO SA-AMOUNT
           PERFORM WRITE-SUM-RTN

           MOVE SPACES TO OUT-SUM-AMT-REC
           MOVE "Total Allowances" TO SA-LABEL
           MOVE TOT-ALLOW TO SA-AMOUNT
           PERFORM WRITE-SUM-RTN

           MOVE SPACES TO OUT-SUM-AMT-REC
           MOVE "Total Mandatory Contributions" TO SA-LABEL
           MOVE TOT-MANDATORY TO SA-AMOUNT
           PERFORM WRITE-SUM-RTN

           MOVE SPACES TO OUT-SUM-AMT-REC
           MOVE "Total Withholding Tax" TO SA-LABEL
           MOVE TOT-TAX TO SA-AMOUNT
           PERFORM WRITE-SUM-RTN

           IF EMP-COUNT > ZERO
               COMPUTE AVG-NET ROUNDED = TOT-NET / EMP-COUNT
           END-IF

           MOVE SPACES TO OUT-SUM-AMT-REC
           MOVE "Average Net Pay" TO SA-LABEL
           MOVE AVG-NET TO SA-AMOUNT
           PERFORM WRITE-SUM-RTN

           MOVE SPACES TO OUT-SUM-AMT-REC
           MOVE "Total Payroll Disbursement" TO SA-LABEL
           MOVE TOT-NET TO SA-AMOUNT
           PERFORM WRITE-SUM-RTN.

      *----------------------------------------------------------------
      * SMALL PRINT HELPERS
      *----------------------------------------------------------------
       EQUAL-RTN.
           MOVE SPACES TO OUT-LINE-REC
           MOVE ALL "=" TO LINE-TEXT
           WRITE OUT-LINE-REC.

       DASH-RTN.
           MOVE SPACES TO OUT-LINE-REC
           MOVE ALL "-" TO LINE-TEXT
           WRITE OUT-LINE-REC.

       WRITE-TV-RTN.
           MOVE ": " TO TV-SEP
           WRITE OUT-TXTVAL-REC.

       WRITE-AMT-RTN.
           MOVE ": " TO AMT-SEP
           WRITE OUT-AMT-REC.

       WRITE-NUM-RTN.
           MOVE ": " TO NUM-SEP
           WRITE OUT-NUM-REC.

       WRITE-SUM-RTN.
           MOVE ": " TO SA-SEP
           WRITE OUT-SUM-AMT-REC.

       FIN-RTN.
           PERFORM CONSOLIDATED-RTN
           CLOSE INFILE OUTFILE.
