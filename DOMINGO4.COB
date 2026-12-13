       IDENTIFICATION DIVISION.
       PROGRAM-ID. CREDIT-CARD-SOA.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT INFILE ASSIGN TO "DOMINGO4.DAT"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT TRANSFILE ASSIGN TO "DOMINGO4T.DAT"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT OUTFILE ASSIGN TO "DOMINGO4.OUT"
               ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.

       FD  INFILE.
       01  IN-REC.
           05 ACCOUNT-NO          PIC X(10).
           05 CARDHOLDER-NAME     PIC X(30).
           05 CARD-NO             PIC X(16).
           05 CARD-TYPE           PIC X(10).
           05 CREDIT-LIMIT        PIC 9(7)V99.
           05 BILLING-DATE.
              10 BILL-YYYY        PIC 9(4).
              10 BILL-MM          PIC 99.
              10 BILL-DD          PIC 99.
           05 PAYMENT-DUE-DATE.
              10 DUE-YYYY         PIC 9(4).
              10 DUE-MM           PIC 99.
              10 DUE-DD           PIC 99.
           05 PREVIOUS-BALANCE    PIC 9(7)V99.
           05 PREVIOUS-MIN-DUE    PIC 9(7)V99.
           05 PAYMENT-AMOUNT      PIC 9(7)V99.
           05 PAYMENT-ON-TIME     PIC X.
           05 ANNUAL-FEE          PIC 9(5)V99.
           05 OTHER-CHARGES       PIC 9(5)V99.
           05 CREDIT-ADJUSTMENT   PIC 9(7)V99.

       FD  TRANSFILE.
       01  TRANS-REC.
           05 TR-DATE.
              10 TR-YYYY          PIC 9(4).
              10 TR-MM            PIC 99.
              10 TR-DD            PIC 99.
           05 TR-NO               PIC X(10).
           05 TR-MERCHANT         PIC X(25).
           05 TR-CATEGORY         PIC X(15).
           05 TR-AMOUNT           PIC 9(6)V99.

       FD  OUTFILE.
       01  OUT-LINE-REC.
           05 LINE-TEXT           PIC X(68).
           05 FILLER              PIC X(12).
       01  OUT-TXT-REC.
           05 TXT-TEXT            PIC X(68).
           05 FILLER              PIC X(12).
       01  OUT-TXTVAL-REC.
           05 TV-LABEL            PIC X(30).
           05 TV-SEP              PIC X(2).
           05 TV-VALUE            PIC X(30).
           05 FILLER              PIC X(18).
       01  OUT-AMT-REC.
           05 AMT-LABEL           PIC X(30).
           05 AMT-SEP             PIC X(2).
           05 AMT-VALUE           PIC Z,ZZZ,ZZ9.99.
           05 FILLER              PIC X(36).
       01  OUT-PURCH-HDG.
           05 H-DATE              PIC X(13).
           05 H-MERCHANT          PIC X(26).
           05 H-CATEGORY          PIC X(16).
           05 H-AMOUNT            PIC X(12).
           05 FILLER              PIC X(13).
       01  OUT-PURCH-REC.
           05 PR-DATE             PIC X(10).
           05 FILLER              PIC X(3).
           05 PR-MERCHANT         PIC X(25).
           05 FILLER              PIC X(1).
           05 PR-CATEGORY         PIC X(15).
           05 FILLER              PIC X(1).
           05 PR-AMOUNT           PIC Z,ZZZ,ZZ9.99.
           05 FILLER              PIC X(13).
       01  OUT-TOTPUR-REC.
           05 TP-LABEL            PIC X(55).
           05 TP-AMOUNT           PIC Z,ZZZ,ZZ9.99.
           05 FILLER              PIC X(13).
       01  OUT-BLANK-REC          PIC X(80).

       WORKING-STORAGE SECTION.
       01  EOF-SW                 PIC X VALUE "N".
       01  SUB                    PIC 9 VALUE ZERO.
       01  WS-PURCH-COUNT         PIC 9 VALUE 5.

       01  PURCH-TABLE.
           05 PURCH-ENTRY OCCURS 5 TIMES.
              10 WP-YYYY          PIC 9(4).
              10 WP-MM            PIC 99.
              10 WP-DD            PIC 99.
              10 WP-MERCHANT      PIC X(25).
              10 WP-CATEGORY      PIC X(15).
              10 WP-AMOUNT        PIC 9(6)V99.

       01  WS-MONTH-NAME          PIC X(9).
       01  WS-STATUS              PIC X(13).
       01  WS-DATE-OUT.
           05 WD-MM               PIC 99.
           05 FILLER              PIC X VALUE "/".
           05 WD-DD               PIC 99.
           05 FILLER              PIC X VALUE "/".
           05 WD-YYYY             PIC 9(4).

       01  WS-FINANCE-RATE        PIC V99 VALUE .03.
       01  WS-MIN-DUE-RATE        PIC V99 VALUE .05.
       01  WS-LATE-CAP            PIC 9(3)V99 VALUE 850.00.
       01  WS-OVERLIMIT-CONST     PIC 9(3)V99 VALUE 500.00.
       01  WS-MIN-DUE-FLOOR       PIC 9(3)V99 VALUE 500.00.

       01  TOTAL-PURCHASES        PIC S9(8)V99.
       01  AVG-PURCHASE           PIC S9(8)V99.
       01  HIGHEST-PURCHASE       PIC S9(8)V99.
       01  LOWEST-PURCHASE        PIC S9(8)V99.
       01  UNPAID-PREV-BAL        PIC S9(8)V99.
       01  EXCESS-PAYMENT         PIC S9(8)V99.
       01  FINANCE-CHARGE         PIC S9(8)V99.
       01  LATE-CHARGE            PIC S9(8)V99.
       01  PRELIM-BALANCE         PIC S9(8)V99.
       01  OVERLIMIT-FEE          PIC S9(8)V99.
       01  TOTAL-FEES             PIC S9(8)V99.
       01  TOTAL-OUTSTANDING      PIC S9(8)V99.
       01  OVERLIMIT-AMOUNT       PIC S9(8)V99.
       01  AVAILABLE-CREDIT       PIC S9(8)V99.
       01  MIN-AMOUNT-DUE         PIC S9(8)V99.

       PROCEDURE DIVISION.

       MAIN-RTN.
           PERFORM INIT-RTN
           PERFORM PROC-RTN UNTIL EOF-SW = "Y"
           PERFORM FIN-RTN
           STOP RUN.

       INIT-RTN.
           OPEN INPUT INFILE
           OPEN INPUT TRANSFILE
           OPEN OUTPUT OUTFILE

           READ INFILE
               AT END
                   MOVE "Y" TO EOF-SW
           END-READ.

       PROC-RTN.
           PERFORM LOAD-TRANS-RTN VARYING SUB FROM 1 BY 1
               UNTIL SUB > 5
           PERFORM COMPUTE-RTN
           PERFORM PRINT-RTN

           READ INFILE
               AT END
                   MOVE "Y" TO EOF-SW
           END-READ.

      *----------------------------------------------------------------
      * LOAD THE 5 PURCHASES OF THIS CARDHOLDER INTO THE TABLE
      *----------------------------------------------------------------
       LOAD-TRANS-RTN.
           READ TRANSFILE
               AT END
                   DISPLAY "TRANSACTION FILE ENDED EARLY"
           END-READ

           MOVE TR-YYYY TO WP-YYYY (SUB)
           MOVE TR-MM TO WP-MM (SUB)
           MOVE TR-DD TO WP-DD (SUB)
           MOVE TR-MERCHANT TO WP-MERCHANT (SUB)
           MOVE TR-CATEGORY TO WP-CATEGORY (SUB)
           MOVE TR-AMOUNT TO WP-AMOUNT (SUB).

      *----------------------------------------------------------------
      * COMPUTATIONS
      *----------------------------------------------------------------
       COMPUTE-RTN.
           PERFORM PURCH-STAT-RTN
           PERFORM PREV-BAL-RTN
           PERFORM FEES-RTN
           PERFORM BALANCE-RTN
           PERFORM LIMIT-RTN
           PERFORM MIN-DUE-RTN
           PERFORM STATUS-RTN.

       PURCH-STAT-RTN.
           MOVE ZERO TO TOTAL-PURCHASES
           MOVE WP-AMOUNT (1) TO HIGHEST-PURCHASE
           MOVE WP-AMOUNT (1) TO LOWEST-PURCHASE
           PERFORM PURCH-LOOP-RTN VARYING SUB FROM 1 BY 1
               UNTIL SUB > 5
           COMPUTE AVG-PURCHASE ROUNDED = TOTAL-PURCHASES / 5.

       PURCH-LOOP-RTN.
           ADD WP-AMOUNT (SUB) TO TOTAL-PURCHASES
           IF WP-AMOUNT (SUB) > HIGHEST-PURCHASE
               MOVE WP-AMOUNT (SUB) TO HIGHEST-PURCHASE
           END-IF
           IF WP-AMOUNT (SUB) < LOWEST-PURCHASE
               MOVE WP-AMOUNT (SUB) TO LOWEST-PURCHASE
           END-IF.

       PREV-BAL-RTN.
           IF PAYMENT-AMOUNT >= PREVIOUS-BALANCE
               MOVE ZERO TO UNPAID-PREV-BAL
               COMPUTE EXCESS-PAYMENT =
                   PAYMENT-AMOUNT - PREVIOUS-BALANCE
           ELSE
               COMPUTE UNPAID-PREV-BAL =
                   PREVIOUS-BALANCE - PAYMENT-AMOUNT
               MOVE ZERO TO EXCESS-PAYMENT
           END-IF.

       FEES-RTN.
           COMPUTE FINANCE-CHARGE ROUNDED =
               UNPAID-PREV-BAL * WS-FINANCE-RATE

           IF PAYMENT-ON-TIME = "N"
               IF PREVIOUS-MIN-DUE < WS-LATE-CAP
                   MOVE PREVIOUS-MIN-DUE TO LATE-CHARGE
               ELSE
                   MOVE WS-LATE-CAP TO LATE-CHARGE
               END-IF
           ELSE
               MOVE ZERO TO LATE-CHARGE
           END-IF.

       BALANCE-RTN.
           COMPUTE PRELIM-BALANCE = PREVIOUS-BALANCE - PAYMENT-AMOUNT
               + TOTAL-PURCHASES + FINANCE-CHARGE + LATE-CHARGE
               + ANNUAL-FEE + OTHER-CHARGES - CREDIT-ADJUSTMENT

           IF PRELIM-BALANCE > CREDIT-LIMIT
               MOVE WS-OVERLIMIT-CONST TO OVERLIMIT-FEE
           ELSE
               MOVE ZERO TO OVERLIMIT-FEE
           END-IF

           COMPUTE TOTAL-FEES = FINANCE-CHARGE + LATE-CHARGE
               + OVERLIMIT-FEE + ANNUAL-FEE + OTHER-CHARGES
           COMPUTE TOTAL-OUTSTANDING = PRELIM-BALANCE + OVERLIMIT-FEE.

       LIMIT-RTN.
           IF TOTAL-OUTSTANDING > CREDIT-LIMIT
               COMPUTE OVERLIMIT-AMOUNT =
                   TOTAL-OUTSTANDING - CREDIT-LIMIT
               MOVE ZERO TO AVAILABLE-CREDIT
           ELSE
               MOVE ZERO TO OVERLIMIT-AMOUNT
               COMPUTE AVAILABLE-CREDIT =
                   CREDIT-LIMIT - TOTAL-OUTSTANDING
           END-IF.

       MIN-DUE-RTN.
           IF TOTAL-OUTSTANDING <= ZERO
               MOVE ZERO TO MIN-AMOUNT-DUE
           ELSE
               COMPUTE MIN-AMOUNT-DUE ROUNDED =
                   TOTAL-OUTSTANDING * WS-MIN-DUE-RATE
               IF MIN-AMOUNT-DUE < WS-MIN-DUE-FLOOR
                   MOVE WS-MIN-DUE-FLOOR TO MIN-AMOUNT-DUE
               END-IF
               IF MIN-AMOUNT-DUE > TOTAL-OUTSTANDING
                   MOVE TOTAL-OUTSTANDING TO MIN-AMOUNT-DUE
               END-IF
           END-IF.

       STATUS-RTN.
           EVALUATE TRUE
               WHEN TOTAL-OUTSTANDING > CREDIT-LIMIT
                   MOVE "OVERLIMIT" TO WS-STATUS
               WHEN PAYMENT-ON-TIME = "N"
                   MOVE "PAST DUE" TO WS-STATUS
               WHEN OTHER
                   MOVE "GOOD STANDING" TO WS-STATUS
           END-EVALUATE.

      *----------------------------------------------------------------
      * PRINTING ONE STATEMENT OF ACCOUNT
      *----------------------------------------------------------------
       PRINT-RTN.
           PERFORM HDG-RTN
           PERFORM ACCT-INFO-RTN
           PERFORM PURCH-HDG-RTN
           PERFORM BILL-SUMMARY-RTN
           PERFORM PURCH-STAT-PRINT-RTN
           PERFORM FOOTER-RTN.

       HDG-RTN.
           INSPECT CARDHOLDER-NAME CONVERTING
               "abcdefghijklmnopqrstuvwxyz"
               TO "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
           INSPECT CARD-TYPE CONVERTING
               "abcdefghijklmnopqrstuvwxyz"
               TO "ABCDEFGHIJKLMNOPQRSTUVWXYZ"

           PERFORM EQUAL-RTN

           MOVE SPACES TO OUT-TXT-REC
           MOVE "                  ABC CREDIT CARD CORPORATION"
             TO TXT-TEXT
           WRITE OUT-TXT-REC

           PERFORM MONTH-NAME-RTN
           MOVE SPACES TO OUT-TXT-REC
           STRING "             MONTHLY CREDIT CARD STATEMENT "
                      DELIMITED BY SIZE
                  WS-MONTH-NAME DELIMITED BY SPACE
                  " " DELIMITED BY SIZE
                  BILL-YYYY DELIMITED BY SIZE
               INTO TXT-TEXT
           WRITE OUT-TXT-REC

           PERFORM EQUAL-RTN

           MOVE SPACES TO OUT-TXTVAL-REC
           MOVE "ACCOUNT NUMBER" TO TV-LABEL
           MOVE ACCOUNT-NO TO TV-VALUE
           PERFORM WRITE-TV-RTN

           MOVE SPACES TO OUT-TXTVAL-REC
           MOVE "CARDHOLDER NAME" TO TV-LABEL
           MOVE CARDHOLDER-NAME TO TV-VALUE
           PERFORM WRITE-TV-RTN

           MOVE SPACES TO OUT-TXTVAL-REC
           MOVE "CARD NUMBER" TO TV-LABEL
           MOVE CARD-NO TO TV-VALUE
           PERFORM WRITE-TV-RTN

           MOVE SPACES TO OUT-TXTVAL-REC
           MOVE "CARD TYPE" TO TV-LABEL
           MOVE CARD-TYPE TO TV-VALUE
           PERFORM WRITE-TV-RTN

           MOVE BILL-MM TO WD-MM
           MOVE BILL-DD TO WD-DD
           MOVE BILL-YYYY TO WD-YYYY
           MOVE SPACES TO OUT-TXTVAL-REC
           MOVE "BILLING DATE" TO TV-LABEL
           MOVE WS-DATE-OUT TO TV-VALUE
           PERFORM WRITE-TV-RTN

           MOVE DUE-MM TO WD-MM
           MOVE DUE-DD TO WD-DD
           MOVE DUE-YYYY TO WD-YYYY
           MOVE SPACES TO OUT-TXTVAL-REC
           MOVE "PAYMENT DUE DATE" TO TV-LABEL
           MOVE WS-DATE-OUT TO TV-VALUE
           PERFORM WRITE-TV-RTN.

       MONTH-NAME-RTN.
           EVALUATE BILL-MM
               WHEN 1
                   MOVE "JANUARY" TO WS-MONTH-NAME
               WHEN 2
                   MOVE "FEBRUARY" TO WS-MONTH-NAME
               WHEN 3
                   MOVE "MARCH" TO WS-MONTH-NAME
               WHEN 4
                   MOVE "APRIL" TO WS-MONTH-NAME
               WHEN 5
                   MOVE "MAY" TO WS-MONTH-NAME
               WHEN 6
                   MOVE "JUNE" TO WS-MONTH-NAME
               WHEN 7
                   MOVE "JULY" TO WS-MONTH-NAME
               WHEN 8
                   MOVE "AUGUST" TO WS-MONTH-NAME
               WHEN 9
                   MOVE "SEPTEMBER" TO WS-MONTH-NAME
               WHEN 10
                   MOVE "OCTOBER" TO WS-MONTH-NAME
               WHEN 11
                   MOVE "NOVEMBER" TO WS-MONTH-NAME
               WHEN 12
                   MOVE "DECEMBER" TO WS-MONTH-NAME
               WHEN OTHER
                   MOVE "UNKNOWN" TO WS-MONTH-NAME
           END-EVALUATE.

       ACCT-INFO-RTN.
           PERFORM DASH-RTN
           MOVE SPACES TO OUT-TXT-REC
           MOVE "ACCOUNT INFORMATION" TO TXT-TEXT
           WRITE OUT-TXT-REC
           PERFORM DASH-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "CREDIT LIMIT" TO AMT-LABEL
           MOVE CREDIT-LIMIT TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "AVAILABLE CREDIT LIMIT" TO AMT-LABEL
           MOVE AVAILABLE-CREDIT TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-TXTVAL-REC
           MOVE "ACCOUNT STATUS" TO TV-LABEL
           MOVE WS-STATUS TO TV-VALUE
           PERFORM WRITE-TV-RTN.

       PURCH-HDG-RTN.
           PERFORM DASH-RTN
           MOVE SPACES TO OUT-TXT-REC
           MOVE "PURCHASE TRANSACTIONS" TO TXT-TEXT
           WRITE OUT-TXT-REC
           PERFORM DASH-RTN

           MOVE SPACES TO OUT-PURCH-HDG
           MOVE "DATE" TO H-DATE
           MOVE "MERCHANT" TO H-MERCHANT
           MOVE "CATEGORY" TO H-CATEGORY
           MOVE "      AMOUNT" TO H-AMOUNT
           WRITE OUT-PURCH-HDG
           PERFORM DASH-RTN

           PERFORM PURCH-LINE-RTN VARYING SUB FROM 1 BY 1
               UNTIL SUB > 5

           PERFORM DASH-RTN
           MOVE SPACES TO OUT-TOTPUR-REC
           MOVE "TOTAL PURCHASES" TO TP-LABEL
           MOVE TOTAL-PURCHASES TO TP-AMOUNT
           WRITE OUT-TOTPUR-REC.

       PURCH-LINE-RTN.
           MOVE WP-MM (SUB) TO WD-MM
           MOVE WP-DD (SUB) TO WD-DD
           MOVE WP-YYYY (SUB) TO WD-YYYY

           MOVE SPACES TO OUT-PURCH-REC
           MOVE WS-DATE-OUT TO PR-DATE
           MOVE WP-MERCHANT (SUB) TO PR-MERCHANT
           MOVE WP-CATEGORY (SUB) TO PR-CATEGORY
           MOVE WP-AMOUNT (SUB) TO PR-AMOUNT
           WRITE OUT-PURCH-REC.

       BILL-SUMMARY-RTN.
           PERFORM DASH-RTN
           MOVE SPACES TO OUT-TXT-REC
           MOVE "BILLING SUMMARY" TO TXT-TEXT
           WRITE OUT-TXT-REC
           PERFORM DASH-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "PREVIOUS OUTSTANDING BALANCE" TO AMT-LABEL
           MOVE PREVIOUS-BALANCE TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "PREVIOUS MINIMUM AMOUNT DUE" TO AMT-LABEL
           MOVE PREVIOUS-MIN-DUE TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "LESS: PAYMENTS RECEIVED" TO AMT-LABEL
           MOVE PAYMENT-AMOUNT TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "UNPAID PREVIOUS BALANCE" TO AMT-LABEL
           MOVE UNPAID-PREV-BAL TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "EXCESS PAYMENT" TO AMT-LABEL
           MOVE EXCESS-PAYMENT TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           PERFORM BLANK-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "ADD: TOTAL PURCHASES" TO AMT-LABEL
           MOVE TOTAL-PURCHASES TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           PERFORM BLANK-RTN

           MOVE SPACES TO OUT-TXT-REC
           MOVE "FEES AND CHARGES:" TO TXT-TEXT
           WRITE OUT-TXT-REC

           MOVE SPACES TO OUT-AMT-REC
           MOVE "  FINANCE CHARGE" TO AMT-LABEL
           MOVE FINANCE-CHARGE TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "  LATE PAYMENT CHARGE" TO AMT-LABEL
           MOVE LATE-CHARGE TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "  ANNUAL MEMBERSHIP FEE" TO AMT-LABEL
           MOVE ANNUAL-FEE TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "  OVERLIMIT FEE" TO AMT-LABEL
           MOVE OVERLIMIT-FEE TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "  OTHER CHARGES" TO AMT-LABEL
           MOVE OTHER-CHARGES TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "TOTAL FEES AND CHARGES" TO AMT-LABEL
           MOVE TOTAL-FEES TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           PERFORM BLANK-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "LESS: CREDIT ADJUSTMENTS" TO AMT-LABEL
           MOVE CREDIT-ADJUSTMENT TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           PERFORM DASH-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "TOTAL OUTSTANDING BALANCE" TO AMT-LABEL
           MOVE TOTAL-OUTSTANDING TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "MINIMUM AMOUNT DUE" TO AMT-LABEL
           MOVE MIN-AMOUNT-DUE TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "OVERLIMIT AMOUNT" TO AMT-LABEL
           MOVE OVERLIMIT-AMOUNT TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE DUE-MM TO WD-MM
           MOVE DUE-DD TO WD-DD
           MOVE DUE-YYYY TO WD-YYYY
           MOVE SPACES TO OUT-TXTVAL-REC
           MOVE "PAYMENT DUE DATE" TO TV-LABEL
           MOVE WS-DATE-OUT TO TV-VALUE
           PERFORM WRITE-TV-RTN.

       PURCH-STAT-PRINT-RTN.
           PERFORM DASH-RTN
           MOVE SPACES TO OUT-TXT-REC
           MOVE "PURCHASE STATISTICS" TO TXT-TEXT
           WRITE OUT-TXT-REC

           MOVE SPACES TO OUT-TXTVAL-REC
           MOVE "TOTAL NUMBER OF PURCHASES" TO TV-LABEL
           MOVE WS-PURCH-COUNT TO TV-VALUE
           PERFORM WRITE-TV-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "AVERAGE PURCHASE AMOUNT" TO AMT-LABEL
           MOVE AVG-PURCHASE TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "HIGHEST PURCHASE AMOUNT" TO AMT-LABEL
           MOVE HIGHEST-PURCHASE TO AMT-VALUE
           PERFORM WRITE-AMT-RTN

           MOVE SPACES TO OUT-AMT-REC
           MOVE "LOWEST PURCHASE AMOUNT" TO AMT-LABEL
           MOVE LOWEST-PURCHASE TO AMT-VALUE
           PERFORM WRITE-AMT-RTN.

       FOOTER-RTN.
           PERFORM EQUAL-RTN
           MOVE SPACES TO OUT-TXT-REC
           MOVE "THANK YOU FOR USING ABC CREDIT CARD." TO TXT-TEXT
           WRITE OUT-TXT-REC
           PERFORM EQUAL-RTN
           PERFORM BLANK-RTN.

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

       BLANK-RTN.
           MOVE SPACES TO OUT-BLANK-REC
           WRITE OUT-BLANK-REC.

       WRITE-TV-RTN.
           MOVE ": " TO TV-SEP
           WRITE OUT-TXTVAL-REC.

       WRITE-AMT-RTN.
           MOVE ": " TO AMT-SEP
           WRITE OUT-AMT-REC.

       FIN-RTN.
           CLOSE INFILE TRANSFILE OUTFILE.
