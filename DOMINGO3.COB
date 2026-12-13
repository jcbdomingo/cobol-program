       IDENTIFICATION DIVISION.
       PROGRAM-ID. EARTHQUAKE-REPORT.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT INFILE ASSIGN TO "DOMINGO3.DAT"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT OUTFILE ASSIGN TO "DOMINGO3.OUT"
               ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.

       FD  INFILE.
       01  IN-REC.
           05 MONTH-IN            PIC 9(2).
           05 EQ-TYPE             PIC X(10).
           05 DAMAGE-RADIUS       PIC 9(3).
           05 PROVINCE-IN         PIC X(10).
           05 INTENSITY           PIC 9.
           05 CASUALTIES          PIC 9(5).

       FD  OUTFILE.
       01  OUT-HDG-1.
           05 FILLER              PIC X(10).
           05 HDG-1-TEXT          PIC X(50).
           05 FILLER              PIC X(30).
       01  OUT-HDG-2.
           05 FILLER              PIC X(23).
           05 HDG-2-TEXT          PIC X(24).
           05 FILLER              PIC X(43).
       01  OUT-HDG-3.
           05 FILLER              PIC X(21).
           05 HDG-3-TEXT          PIC X(28).
           05 FILLER              PIC X(41).
       01  OUT-BLANK-REC          PIC X(90).
       01  OUT-COL-HDG.
           05 H-TYPE              PIC X(21).
           05 H-RADIUS            PIC X(19).
           05 H-PROVINCE          PIC X(20).
           05 H-INTENSITY         PIC X(12).
           05 H-CAS               PIC X(17).
           05 FILLER              PIC X(1).
       01  OUT-PIC-HDG.
           05 P-TYPE              PIC X(21).
           05 P-RADIUS            PIC X(19).
           05 P-PROVINCE          PIC X(20).
           05 P-INTENSITY         PIC X(12).
           05 P-CAS               PIC X(17).
           05 FILLER              PIC X(1).
       01  OUT-DETAIL-REC.
           05 TYPE-OUT            PIC X(10).
           05 FILLER              PIC X(11).
           05 RADIUS-OUT          PIC 999.
           05 FILLER              PIC X(16).
           05 PROVINCE-OUT        PIC X(15).
           05 FILLER              PIC X(5).
           05 INTENSITY-OUT       PIC 9.
           05 FILLER              PIC X(11).
           05 CAS-OUT             PIC 99,999.
           05 FILLER              PIC X(12).
       01  OUT-TEXT-REC.
           05 TXT-TEXT            PIC X(80).
           05 FILLER              PIC X(10).
       01  OUT-YR-EQ-REC.
           05 YE-LABEL            PIC X(39).
           05 YE-COUNT            PIC 999.
           05 FILLER              PIC X(48).
       01  OUT-YR-CAS-REC.
           05 YC-LABEL            PIC X(38).
           05 YC-COUNT            PIC Z,ZZZ,999.
           05 FILLER              PIC X(43).

       WORKING-STORAGE SECTION.
       01  EOF-SW                 PIC X VALUE "N".
       01  OLD-MONTH              PIC 99 VALUE ZERO.
       01  WS-MONTH-NAME          PIC X(12).
       01  WS-MONTH-COUNT-ED      PIC ZZZ,ZZZ.

       01  MONTH-EQ-COUNT         PIC 9(3) VALUE ZERO.
       01  YEAR-EQ-COUNT          PIC 9(3) VALUE ZERO.
       01  YEAR-CASUALTIES        PIC 9(7) VALUE ZERO.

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
               MOVE MONTH-IN TO OLD-MONTH
               PERFORM SUB-HDG-RTN
           END-IF.

       HDG-RTN.
           MOVE SPACES TO OUT-HDG-1
           MOVE "Philippine Institute of Volcanology and Seismology"
             TO HDG-1-TEXT
           WRITE OUT-HDG-1

           MOVE SPACES TO OUT-HDG-2
           MOVE "Quezon City, Philippines" TO HDG-2-TEXT
           WRITE OUT-HDG-2

           MOVE SPACES TO OUT-BLANK-REC
           WRITE OUT-BLANK-REC

           MOVE SPACES TO OUT-HDG-3
           MOVE "Earthquake Monitoring Report" TO HDG-3-TEXT
           WRITE OUT-HDG-3.

       SUB-HDG-RTN.
           MOVE SPACES TO OUT-BLANK-REC
           WRITE OUT-BLANK-REC

           MOVE SPACES TO OUT-COL-HDG
           MOVE "Type of Earthquake" TO H-TYPE
           MOVE "Radius of Damage" TO H-RADIUS
           MOVE "Affected Province" TO H-PROVINCE
           MOVE "Intensity" TO H-INTENSITY
           MOVE "No. of Casualties" TO H-CAS
           WRITE OUT-COL-HDG

           MOVE SPACES TO OUT-PIC-HDG
           MOVE "X(10)" TO P-TYPE
           MOVE "999" TO P-RADIUS
           MOVE "X(15)" TO P-PROVINCE
           MOVE "9" TO P-INTENSITY
           MOVE "99,999" TO P-CAS
           WRITE OUT-PIC-HDG.

       PROC-RTN.
           IF MONTH-IN NOT = OLD-MONTH
               PERFORM BREAK-RTN
           END-IF

           MOVE SPACES TO OUT-DETAIL-REC
           MOVE EQ-TYPE TO TYPE-OUT
           MOVE DAMAGE-RADIUS TO RADIUS-OUT
           MOVE PROVINCE-IN TO PROVINCE-OUT
           MOVE INTENSITY TO INTENSITY-OUT
           MOVE CASUALTIES TO CAS-OUT
           WRITE OUT-DETAIL-REC

           ADD 1 TO MONTH-EQ-COUNT
           ADD 1 TO YEAR-EQ-COUNT
           ADD CASUALTIES TO YEAR-CASUALTIES

           READ INFILE
               AT END
                   MOVE "Y" TO EOF-SW
           END-READ.

       BREAK-RTN.
           PERFORM FOOTER-RTN

           MOVE ZERO TO MONTH-EQ-COUNT

           MOVE MONTH-IN TO OLD-MONTH
           PERFORM SUB-HDG-RTN.

       FOOTER-RTN.
           PERFORM MONTH-NAME-RTN
           MOVE MONTH-EQ-COUNT TO WS-MONTH-COUNT-ED

           MOVE SPACES TO OUT-TEXT-REC
           STRING "Total Number of Earthquake for " DELIMITED BY SIZE
                  WS-MONTH-NAME DELIMITED BY SPACE
                  ": " DELIMITED BY SIZE
                  WS-MONTH-COUNT-ED DELIMITED BY SIZE
               INTO TXT-TEXT
           WRITE OUT-TEXT-REC.

      * MONTH NAME OF THE GROUP THAT IS ENDING (OLD-MONTH)
       MONTH-NAME-RTN.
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
           IF YEAR-EQ-COUNT > ZERO
               PERFORM FOOTER-RTN
           END-IF

           MOVE SPACES TO OUT-BLANK-REC
           WRITE OUT-BLANK-REC

           MOVE SPACES TO OUT-YR-EQ-REC
           MOVE "Total no. of Earthquakes for the Year: " TO YE-LABEL
           MOVE YEAR-EQ-COUNT TO YE-COUNT
           WRITE OUT-YR-EQ-REC

           MOVE SPACES TO OUT-YR-CAS-REC
           MOVE "Total no. of Casualties for the Year: " TO YC-LABEL
           MOVE YEAR-CASUALTIES TO YC-COUNT
           WRITE OUT-YR-CAS-REC

           CLOSE INFILE OUTFILE.
