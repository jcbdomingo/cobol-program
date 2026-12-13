       IDENTIFICATION DIVISION.
       PROGRAM-ID. ELECTRIC-BILLING.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT INFILE ASSIGN TO "DOMINGO1.DAT"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT OUTFILE ASSIGN TO "DOMINGO1.OUT"
               ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.

       FD  INFILE.
       01  IN-REC.
           05 ACCOUNT-NO          PIC X(5).
           05 CUSTOMER-NAME       PIC X(20).
           05 KWH-IN              PIC 999.
           05 ACCOUNT-CODE        PIC A.

       FD  OUTFILE.
       01  OUT-HDG-1.
           05 FILLER              PIC X(23).
           05 HDG-1-TEXT          PIC X(25).
           05 FILLER              PIC X(32).
       01  OUT-HDG-2.
           05 FILLER              PIC X(28).
           05 HDG-2-TEXT          PIC X(14).
           05 FILLER              PIC X(38).
       01  OUT-BLANK-REC          PIC X(80).
       01  OUT-CAT-REC.
           05 CAT-LABEL           PIC X(18).
           05 CAT-NAME            PIC X(11).
           05 FILLER              PIC X(51).
       01  OUT-COL-HDG.
           05 H-ACCT              PIC X(16).
           05 H-NAME              PIC X(24).
           05 H-KWH               PIC X(20).
           05 H-BILL              PIC X(12).
           05 FILLER              PIC X(8).
       01  OUT-PIC-HDG.
           05 P-ACCT              PIC X(16).
           05 P-NAME              PIC X(24).
           05 P-KWH               PIC X(20).
           05 P-BILL              PIC X(12).
           05 FILLER              PIC X(8).
       01  OUT-DETAIL-REC.
           05 ACCT-OUT            PIC X(5).
           05 FILLER              PIC X(11).
           05 NAME-OUT            PIC X(20).
           05 FILLER              PIC X(4).
           05 KWH-OUT             PIC 9999.
           05 FILLER              PIC X(16).
           05 BILL-OUT            PIC Z,ZZ9.99.
           05 FILLER              PIC X(12).
       01  OUT-TCUST-REC.
           05 TC-LABEL            PIC X(22).
           05 TC-COUNT            PIC ZZ9.
           05 FILLER              PIC X(55).
       01  OUT-TKWH-REC.
           05 TK-LABEL            PIC X(22).
           05 TK-COUNT            PIC Z,ZZ9.
           05 FILLER              PIC X(53).
       01  OUT-TBILL-REC.
           05 TB-LABEL            PIC X(22).
           05 TB-AMOUNT           PIC Z,ZZZ,ZZ9.99.
           05 FILLER              PIC X(46).
       01  OUT-SUM-HDG.
           05 SUM-TEXT            PIC X(8).
           05 FILLER              PIC X(72).

       WORKING-STORAGE SECTION.
       01  EOF-SW                 PIC X VALUE "N".
       01  OLD-ACCOUNT-CODE       PIC A VALUE SPACE.
       01  WS-RATE                PIC 99 VALUE ZERO.
       01  WS-BILL                PIC 9(6)V99 VALUE ZERO.

       01  CAT-CUSTOMERS          PIC 99 VALUE ZERO.
       01  CAT-KWH                PIC 9(4) VALUE ZERO.
       01  CAT-BILL               PIC 9(6)V99 VALUE ZERO.

       01  GRAND-CUSTOMERS        PIC 999 VALUE ZERO.
       01  GRAND-KWH              PIC 9(5) VALUE ZERO.
       01  GRAND-BILL             PIC 9(7)V99 VALUE ZERO.

       PROCEDURE DIVISION.

       MAIN-RTN.
           PERFORM INIT-RTN
           PERFORM PROC-RTN UNTIL EOF-SW = "Y"
           PERFORM FIN-RTN
           STOP RUN.

       INIT-RTN.
           OPEN INPUT INFILE
           OPEN OUTPUT OUTFILE

           PERFORM HDG-RTN

           READ INFILE
               AT END
                   MOVE "Y" TO EOF-SW
           END-READ

           IF EOF-SW NOT = "Y"
               MOVE ACCOUNT-CODE TO OLD-ACCOUNT-CODE
               PERFORM SUB-HDG-RTN
           END-IF.

       HDG-RTN.
           MOVE SPACES TO OUT-HDG-1
           MOVE "BROWNOUT ELECTRIC COMPANY" TO HDG-1-TEXT
           WRITE OUT-HDG-1

           MOVE SPACES TO OUT-HDG-2
           MOVE "BILLING REPORT" TO HDG-2-TEXT
           WRITE OUT-HDG-2.

       SUB-HDG-RTN.
           MOVE SPACES TO OUT-BLANK-REC
           WRITE OUT-BLANK-REC

           MOVE SPACES TO OUT-CAT-REC
           MOVE "ACCOUNT CATEGORY: " TO CAT-LABEL
           EVALUATE ACCOUNT-CODE
               WHEN "R"
                   MOVE "RESIDENTIAL" TO CAT-NAME
               WHEN "C"
                   MOVE "COMMERCIAL" TO CAT-NAME
               WHEN "I"
                   MOVE "INDUSTRIAL" TO CAT-NAME
               WHEN OTHER
                   MOVE "UNKNOWN" TO CAT-NAME
           END-EVALUATE
           WRITE OUT-CAT-REC

           MOVE SPACES TO OUT-COL-HDG
           MOVE "Account No" TO H-ACCT
           MOVE "Customer Name" TO H-NAME
           MOVE "Kilowatt Hours" TO H-KWH
           MOVE "Bill Charges" TO H-BILL
           WRITE OUT-COL-HDG

           MOVE SPACES TO OUT-PIC-HDG
           MOVE "X(5)" TO P-ACCT
           MOVE "X(20)" TO P-NAME
           MOVE "9(4)" TO P-KWH
           MOVE "Z,ZZ9.99" TO P-BILL
           WRITE OUT-PIC-HDG.

       PROC-RTN.
           IF ACCOUNT-CODE NOT = OLD-ACCOUNT-CODE
               PERFORM BREAK-RTN
           END-IF

           PERFORM COMPUTE-RTN

           MOVE SPACES TO OUT-DETAIL-REC
           MOVE ACCOUNT-NO TO ACCT-OUT
           MOVE CUSTOMER-NAME TO NAME-OUT
           MOVE KWH-IN TO KWH-OUT
           MOVE WS-BILL TO BILL-OUT
           WRITE OUT-DETAIL-REC

           READ INFILE
               AT END
                   MOVE "Y" TO EOF-SW
           END-READ.

       COMPUTE-RTN.
           EVALUATE ACCOUNT-CODE
               WHEN "R"
                   MOVE 14 TO WS-RATE
               WHEN "C"
                   MOVE 28 TO WS-RATE
               WHEN "I"
                   MOVE 42 TO WS-RATE
               WHEN OTHER
                   MOVE 0 TO WS-RATE
           END-EVALUATE

           COMPUTE WS-BILL = KWH-IN * WS-RATE

           ADD 1 TO CAT-CUSTOMERS
           ADD KWH-IN TO CAT-KWH
           ADD WS-BILL TO CAT-BILL
           ADD 1 TO GRAND-CUSTOMERS
           ADD KWH-IN TO GRAND-KWH
           ADD WS-BILL TO GRAND-BILL.

       BREAK-RTN.
           PERFORM FOOTER-RTN

           MOVE ZERO TO CAT-CUSTOMERS
                        CAT-KWH
                        CAT-BILL

           MOVE ACCOUNT-CODE TO OLD-ACCOUNT-CODE
           PERFORM SUB-HDG-RTN.

       FOOTER-RTN.
           MOVE SPACES TO OUT-TCUST-REC
           MOVE "Total Customers: " TO TC-LABEL
           MOVE CAT-CUSTOMERS TO TC-COUNT
           WRITE OUT-TCUST-REC

           MOVE SPACES TO OUT-TKWH-REC
           MOVE "Total Kilowatt Hours: " TO TK-LABEL
           MOVE CAT-KWH TO TK-COUNT
           WRITE OUT-TKWH-REC

           MOVE SPACES TO OUT-TBILL-REC
           MOVE "Total Bill: " TO TB-LABEL
           MOVE CAT-BILL TO TB-AMOUNT
           WRITE OUT-TBILL-REC.

       FIN-RTN.
           IF CAT-CUSTOMERS > ZERO
               PERFORM FOOTER-RTN
           END-IF

           MOVE SPACES TO OUT-BLANK-REC
           WRITE OUT-BLANK-REC

           MOVE SPACES TO OUT-SUM-HDG
           MOVE "SUMMARY:" TO SUM-TEXT
           WRITE OUT-SUM-HDG

           MOVE SPACES TO OUT-TCUST-REC
           MOVE "Total Customers: " TO TC-LABEL
           MOVE GRAND-CUSTOMERS TO TC-COUNT
           WRITE OUT-TCUST-REC

           MOVE SPACES TO OUT-TKWH-REC
           MOVE "Total Kilowatt Hours: " TO TK-LABEL
           MOVE GRAND-KWH TO TK-COUNT
           WRITE OUT-TKWH-REC

           MOVE SPACES TO OUT-TBILL-REC
           MOVE "Total Bill: " TO TB-LABEL
           MOVE GRAND-BILL TO TB-AMOUNT
           WRITE OUT-TBILL-REC

           CLOSE INFILE OUTFILE.
