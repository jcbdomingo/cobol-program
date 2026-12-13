       IDENTIFICATION DIVISION.
       PROGRAM-ID. WEATHER-REPORT.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT INFILE ASSIGN TO "DOMINGO2.DAT"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT OUTFILE ASSIGN TO "DOMINGO2.OUT"
               ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.

       FD  INFILE.
       01  IN-REC.
           05 YEAR-IN             PIC 9(4).
           05 MONTH-IN            PIC 99.
           05 STORM-NAME          PIC X(10).
           05 SIGNAL-NO           PIC 9.
           05 SPEED-KPH           PIC 999.
           05 AFFECTED-AREA       PIC X(10).
           05 CASUALTIES          PIC 9(4).

       FD  OUTFILE.
       01  OUT-HDG-1.
           05 FILLER              PIC X(31).
           05 HDG-1-TEXT          PIC X(7).
           05 FILLER              PIC X(42).
       01  OUT-HDG-2.
           05 FILLER              PIC X(23).
           05 HDG-2-TEXT          PIC X(24).
           05 FILLER              PIC X(33).
       01  OUT-HDG-3.
           05 FILLER              PIC X(27).
           05 HDG-3-TEXT          PIC X(14).
           05 FILLER              PIC X(39).
       01  OUT-BLANK-REC          PIC X(80).
       01  OUT-COL-HDG.
           05 H-MONTH             PIC X(16).
           05 H-STORM             PIC X(16).
           05 H-SPEED             PIC X(8).
           05 H-AREA              PIC X(16).
           05 H-CAS               PIC X(10).
           05 FILLER              PIC X(14).
       01  OUT-PIC-HDG.
           05 P-MONTH             PIC X(16).
           05 P-STORM             PIC X(16).
           05 P-SPEED             PIC X(8).
           05 P-AREA              PIC X(16).
           05 P-CAS               PIC X(10).
           05 FILLER              PIC X(14).
       01  OUT-DETAIL-REC.
           05 MONTH-OUT           PIC X(12).
           05 FILLER              PIC X(4).
           05 STORM-OUT           PIC X(10).
           05 FILLER              PIC X(6).
           05 SPEED-OUT           PIC 999.
           05 FILLER              PIC X(5).
           05 AREA-OUT            PIC X(10).
           05 FILLER              PIC X(6).
           05 CAS-OUT             PIC 9(5).
           05 FILLER              PIC X(19).
       01  OUT-TEXT-REC.
           05 TXT-TEXT            PIC X(70).
           05 FILLER              PIC X(10).
       01  OUT-YR-STORM-REC.
           05 YS-LABEL            PIC X(34).
           05 YS-COUNT            PIC ZZ9.
           05 FILLER              PIC X(43).
       01  OUT-YR-AREA-REC.
           05 YA-LABEL            PIC X(20).
           05 YA-AREA             PIC X(10).
           05 FILLER              PIC X(50).
       01  OUT-YR-CAS-REC.
           05 YC-LABEL            PIC X(38).
           05 YC-COUNT            PIC Z,ZZ9,999.
           05 FILLER              PIC X(33).

       WORKING-STORAGE SECTION.
       01  EOF-SW                 PIC X VALUE "N".
       01  COVERED-YEAR           PIC 9(4) VALUE 2025.
       01  OLD-MONTH              PIC 99 VALUE ZERO.
       01  WS-MONTH-NAME          PIC X(12).
       01  WS-MONTH-COUNT-ED      PIC Z9.

       01  MONTH-STORMS           PIC 99 VALUE ZERO.
       01  YEAR-STORMS            PIC 999 VALUE ZERO.
       01  YEAR-CASUALTIES        PIC 9(7) VALUE ZERO.
       01  MAX-CASUALTIES         PIC 9(4) VALUE ZERO.
       01  MOST-AFFECTED-AREA     PIC X(10) VALUE SPACES.
       01  REJECTED-COUNT         PIC 999 VALUE ZERO.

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
           END-READ.

       HDG-RTN.
           MOVE SPACES TO OUT-HDG-1
           MOVE "PAG-ASA" TO HDG-1-TEXT
           WRITE OUT-HDG-1

           MOVE SPACES TO OUT-HDG-2
           MOVE "Quezon City, Philippines" TO HDG-2-TEXT
           WRITE OUT-HDG-2

           MOVE SPACES TO OUT-BLANK-REC
           WRITE OUT-BLANK-REC

           MOVE SPACES TO OUT-HDG-3
           MOVE "Weather Report" TO HDG-3-TEXT
           WRITE OUT-HDG-3.

       SUB-HDG-RTN.
           MOVE SPACES TO OUT-BLANK-REC
           WRITE OUT-BLANK-REC

           MOVE SPACES TO OUT-COL-HDG
           MOVE "MONTH" TO H-MONTH
           MOVE "NAME OF STORM" TO H-STORM
           MOVE "SPEED" TO H-SPEED
           MOVE "AFFECTED AREA" TO H-AREA
           MOVE "CASUALTIES" TO H-CAS
           WRITE OUT-COL-HDG

           MOVE SPACES TO OUT-PIC-HDG
           MOVE "PIC X(12)" TO P-MONTH
           MOVE "PIC X(10)" TO P-STORM
           MOVE "PIC 999" TO P-SPEED
           MOVE "PIC X(10)" TO P-AREA
           MOVE "PIC 9(5)" TO P-CAS
           WRITE OUT-PIC-HDG.

       PROC-RTN.
      *    VALIDATE THE YEAR (AND MONTH) BEFORE PROCESSING
           IF YEAR-IN = COVERED-YEAR
              AND MONTH-IN >= 1 AND MONTH-IN <= 12
               PERFORM VALID-RTN
           ELSE
               ADD 1 TO REJECTED-COUNT
           END-IF

           READ INFILE
               AT END
                   MOVE "Y" TO EOF-SW
           END-READ.

       VALID-RTN.
           IF MONTH-IN NOT = OLD-MONTH
               PERFORM BREAK-RTN
           END-IF

           PERFORM MONTH-NAME-RTN

           MOVE SPACES TO OUT-DETAIL-REC
           MOVE WS-MONTH-NAME TO MONTH-OUT
           MOVE STORM-NAME TO STORM-OUT
           MOVE SPEED-KPH TO SPEED-OUT
           MOVE AFFECTED-AREA TO AREA-OUT
           MOVE CASUALTIES TO CAS-OUT
           WRITE OUT-DETAIL-REC

           ADD 1 TO MONTH-STORMS
           ADD 1 TO YEAR-STORMS
           ADD CASUALTIES TO YEAR-CASUALTIES

           IF CASUALTIES > MAX-CASUALTIES
               MOVE CASUALTIES TO MAX-CASUALTIES
               MOVE AFFECTED-AREA TO MOST-AFFECTED-AREA
           END-IF.

       BREAK-RTN.
      *    OLD-MONTH = 0 MEANS THIS IS THE FIRST VALID RECORD
           IF OLD-MONTH NOT = ZERO
               PERFORM FOOTER-RTN
           END-IF

           MOVE ZERO TO MONTH-STORMS
           MOVE MONTH-IN TO OLD-MONTH
           PERFORM SUB-HDG-RTN.

       FOOTER-RTN.
           PERFORM OLD-MONTH-NAME-RTN
           MOVE MONTH-STORMS TO WS-MONTH-COUNT-ED

           MOVE SPACES TO OUT-TEXT-REC
           STRING "Total no. of Storms for " DELIMITED BY SIZE
                  WS-MONTH-NAME DELIMITED BY SPACE
                  ": " DELIMITED BY SIZE
                  WS-MONTH-COUNT-ED DELIMITED BY SIZE
               INTO TXT-TEXT
           WRITE OUT-TEXT-REC.

       MONTH-NAME-RTN.
           EVALUATE MONTH-IN
               WHEN 1
                   MOVE "January" TO WS-MONTH-NAME
               WHEN 2
                   MOVE "February" TO WS-MONTH-NAME
               WHEN 3
                   MOVE "March" TO WS-MONTH-NAME
               WHEN 4
                   MOVE "April" TO WS-MONTH-NAME
               WHEN 5
                   MOVE "May" TO WS-MONTH-NAME
               WHEN 6
                   MOVE "June" TO WS-MONTH-NAME
               WHEN 7
                   MOVE "July" TO WS-MONTH-NAME
               WHEN 8
                   MOVE "August" TO WS-MONTH-NAME
               WHEN 9
                   MOVE "September" TO WS-MONTH-NAME
               WHEN 10
                   MOVE "October" TO WS-MONTH-NAME
               WHEN 11
                   MOVE "November" TO WS-MONTH-NAME
               WHEN 12
                   MOVE "December" TO WS-MONTH-NAME
           END-EVALUATE.

      * SAME LOOKUP, BUT FOR THE MONTH THAT JUST ENDED (OLD-MONTH)
       OLD-MONTH-NAME-RTN.
           EVALUATE OLD-MONTH
               WHEN 1
                   MOVE "January" TO WS-MONTH-NAME
               WHEN 2
                   MOVE "February" TO WS-MONTH-NAME
               WHEN 3
                   MOVE "March" TO WS-MONTH-NAME
               WHEN 4
                   MOVE "April" TO WS-MONTH-NAME
               WHEN 5
                   MOVE "May" TO WS-MONTH-NAME
               WHEN 6
                   MOVE "June" TO WS-MONTH-NAME
               WHEN 7
                   MOVE "July" TO WS-MONTH-NAME
               WHEN 8
                   MOVE "August" TO WS-MONTH-NAME
               WHEN 9
                   MOVE "September" TO WS-MONTH-NAME
               WHEN 10
                   MOVE "October" TO WS-MONTH-NAME
               WHEN 11
                   MOVE "November" TO WS-MONTH-NAME
               WHEN 12
                   MOVE "December" TO WS-MONTH-NAME
           END-EVALUATE.

       FIN-RTN.
           IF OLD-MONTH NOT = ZERO
               PERFORM FOOTER-RTN
           END-IF

           MOVE SPACES TO OUT-BLANK-REC
           WRITE OUT-BLANK-REC

           MOVE SPACES TO OUT-YR-STORM-REC
           MOVE "Total No. of Storms for the Year: " TO YS-LABEL
           MOVE YEAR-STORMS TO YS-COUNT
           WRITE OUT-YR-STORM-REC

           MOVE SPACES TO OUT-YR-AREA-REC
           MOVE "Most Affected Area: " TO YA-LABEL
           MOVE MOST-AFFECTED-AREA TO YA-AREA
           WRITE OUT-YR-AREA-REC

           MOVE SPACES TO OUT-YR-CAS-REC
           MOVE "Total No. of Casualties for the Year: " TO YC-LABEL
           MOVE YEAR-CASUALTIES TO YC-COUNT
           WRITE OUT-YR-CAS-REC

           CLOSE INFILE OUTFILE

           DISPLAY "RECORDS REJECTED (INVALID YEAR/MONTH): "
                   REJECTED-COUNT.
