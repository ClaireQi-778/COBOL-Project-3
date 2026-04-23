      ******************************************************************
      * Author: GROUP
      * Date: 07 April 2025
      * Purpose: Generate an investment report using external components
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. Project3-3.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT STOCK-FILE-IN ASSIGN TO "../STOCKS.TXT"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS STOCK-FILE-STATUS.
           SELECT PORTFOLIO-FILE-IN ASSIGN TO "../PORTFOLIO.DAT"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS SEQUENTIAL
               RECORD KEY IS PORTFOLIO-SYMBOL
               FILE STATUS IS PORT-FILE-STATUS.
           SELECT REPORT-FILE-OUT ASSIGN TO "../REPORT.TXT"
               ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  STOCK-FILE-IN.
       01  STOCK-RECORD.
           05  STOCK-SYMBOL        PIC X(7).
           05  STOCK-NAME          PIC X(25).
           05  CLOSING-PRICING     PIC 9(4)V99.

       FD  PORTFOLIO-FILE-IN.
       01  PORTFOLIO-RECORD.
           05  PORTFOLIO-SYMBOL    PIC X(7).
           05  NUM-SHARES          PIC 9(5).
           05  AVG-COST            PIC 9(4)V99.

       FD  REPORT-FILE-OUT.
       01  REPORT-LINE             PIC X(130).

       WORKING-STORAGE SECTION.
       01  MY-FIELDS.
           05  STOCK-EOF-FLAG      PIC A VALUE "N".
           05  PORT-EOF-FLAG       PIC A VALUE "N".
           05  FOUND-FLAG          PIC A VALUE "N".
           05  EOF-FLAG            PIC A VALUE "N".
           05  SUB-1               PIC 9(2).
           05  STOCK-FILE-STATUS   PIC X(2).
           05  PORT-FILE-STATUS    PIC X(2).
           05  READ-COUNT          PIC 9(5) VALUE 0.
           05  WRITE-COUNT         PIC 9(5) VALUE 0.
           05  DISPLAY-READ        PIC ZZZZ9.
           05  DISPLAY-WRITE       PIC ZZZZ9.

           05  STOCK-TABLE OCCURS 20 TIMES.
               10  STOCK-SYMBOL-TBL    PIC X(7).
               10  STOCK-NAME-TBL      PIC X(25).
               10  CLOSING-PRICING-TBL PIC 9(4)V99.

           05  CALC-AREA.
               10  MARKET-VAL      PIC S9(7)V99.
               10  COST-BASE       PIC S9(7)V99.
               10  GAIN-LOSS       PIC S9(7)V99.


       01  REPORT-DATA.
           05  REPORT-DASH         PIC X(130) VALUE ALL "=".
           05  REPORT-HEADER.
               10  FILLER          PIC X(25) VALUE "STOCK NAME".
               10  FILLER          PIC X(3)  VALUE SPACES.
               10  FILLER          PIC X(7)  VALUE "#SHARES".
               10  FILLER          PIC X(3)  VALUE SPACES.
               10  FILLER          PIC X(9)  VALUE "UNIT COST".
               10  FILLER          PIC X(3)  VALUE SPACES.
               10  FILLER          PIC X(10) VALUE "AT CLOSING".
               10  FILLER          PIC X(3)  VALUE SPACES.
               10  FILLER          PIC X(9)  VALUE "COST BASE".
               10  FILLER          PIC X(3)  VALUE SPACES.
               10  FILLER          PIC X(12) VALUE "MARKET VALUE".
               10  FILLER          PIC X(3)  VALUE SPACES.
               10  FILLER          PIC X(9)  VALUE "GAIN/LOSS".
           05  REPORT-DETAIL.
               10  RPT-NAME        PIC X(25).
               10  FILLER          PIC X(3)  VALUE SPACES.
               10  RPT-SHARES      PIC ZZZZ,ZZ9.
               10  FILLER          PIC X(3)  VALUE SPACES.
               10  RPT-COST        PIC $$,$$9.99.
               10  FILLER          PIC X(3)  VALUE SPACES.
               10  RPT-PRICE       PIC $$,$$9.99.
               10  FILLER          PIC X(3)  VALUE SPACES.
               10  RPT-BASE        PIC $$$,$$9.99.
               10  FILLER          PIC X(3)  VALUE SPACES.
               10  RPT-MARKET      PIC $$$,$$9.99.
               10  FILLER          PIC X(3)  VALUE SPACES.
               10  RPT-GAIN        PIC $$$,$$9.99-.
           05  AUDIT-LINE.
               10  FILLER          PIC X(14) VALUE "RECORDS READ ".
               10  READ-CTR-OUT    PIC ZZZZ9.
               10  FILLER          PIC X(3)  VALUE SPACES.
               10  FILLER          PIC X(17) VALUE "RECORDS WRITTEN ".
               10  WRITE-CTR-OUT   PIC ZZZZ9.

       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
           PERFORM 201-INITIALIZE
           IF STOCK-FILE-STATUS = "00" AND PORT-FILE-STATUS = "00"
               PERFORM 202-PROCESS-REPORT
           END-IF
           PERFORM 203-TERMINATE
           STOP RUN.

       201-INITIALIZE.
           OPEN INPUT STOCK-FILE-IN
           IF STOCK-FILE-STATUS NOT = "00"
               DISPLAY "Error opening STOCKS.TXT: " STOCK-FILE-STATUS
               STOP RUN
           END-IF
           OPEN INPUT PORTFOLIO-FILE-IN
           IF PORT-FILE-STATUS NOT = "00"
               DISPLAY "Error opening PORTFOLIO.DAT: " PORT-FILE-STATUS
               STOP RUN
           END-IF
           OPEN OUTPUT REPORT-FILE-OUT
           PERFORM 301-LOAD-STOCK-TABLE VARYING SUB-1 FROM 1 BY 1
               UNTIL SUB-1 > 20 OR EOF-FLAG = "Y"
           WRITE REPORT-LINE FROM REPORT-DASH
           ADD 1 TO WRITE-COUNT
           WRITE REPORT-LINE FROM REPORT-HEADER
           ADD 1 TO WRITE-COUNT
           WRITE REPORT-LINE FROM REPORT-DASH
           ADD 1 TO WRITE-COUNT.

       202-PROCESS-REPORT.
           READ PORTFOLIO-FILE-IN
               AT END MOVE "Y" TO EOF-FLAG
               NOT AT END
                   ADD 1 TO READ-COUNT
                   PERFORM 302-WRITE-REPORT-LINE
           END-READ
           IF EOF-FLAG = "N"
               PERFORM 202-PROCESS-REPORT
           END-IF.

       203-TERMINATE.
           WRITE REPORT-LINE FROM REPORT-DASH
           ADD 1 TO WRITE-COUNT
           MOVE READ-COUNT TO READ-CTR-OUT
           MOVE WRITE-COUNT TO WRITE-CTR-OUT
           WRITE REPORT-LINE FROM AUDIT-LINE AFTER ADVANCING 1 LINE
           ADD 1 TO WRITE-COUNT
           MOVE READ-COUNT TO DISPLAY-READ
           MOVE WRITE-COUNT TO DISPLAY-WRITE
           DISPLAY "Records read from PORTFOLIO.DAT: " DISPLAY-READ
           DISPLAY "Records written to REPORT.TXT: " DISPLAY-WRITE
           CLOSE STOCK-FILE-IN
           CLOSE PORTFOLIO-FILE-IN
           CLOSE REPORT-FILE-OUT.

       301-LOAD-STOCK-TABLE.
           READ STOCK-FILE-IN
               AT END MOVE "Y" TO EOF-FLAG
               NOT AT END
                   MOVE STOCK-RECORD TO STOCK-TABLE(SUB-1)
           END-READ.

       302-WRITE-REPORT-LINE.
           MOVE "N" TO FOUND-FLAG

           *> Safely loop through the array and break immediately when found
           PERFORM VARYING SUB-1 FROM 1 BY 1 UNTIL SUB-1 > 20
               IF STOCK-SYMBOL-TBL(SUB-1) = PORTFOLIO-SYMBOL
                   MOVE "Y" TO FOUND-FLAG
                   EXIT PERFORM
               END-IF
           END-PERFORM

           MOVE NUM-SHARES TO RPT-SHARES
           MOVE AVG-COST TO RPT-COST
           COMPUTE COST-BASE = NUM-SHARES * AVG-COST

           *> Because of the EXIT PERFORM above, SUB-1 is locked on the correct index
           IF FOUND-FLAG = "Y"
               MOVE STOCK-NAME-TBL(SUB-1) TO RPT-NAME
               MOVE CLOSING-PRICING-TBL(SUB-1) TO RPT-PRICE
            COMPUTE MARKET-VAL = NUM-SHARES * CLOSING-PRICING-TBL(SUB-1)
           ELSE
               MOVE "UNKNOWN STOCK" TO RPT-NAME
               MOVE ZEROS TO RPT-PRICE
               MOVE ZEROS TO MARKET-VAL
           END-IF

           COMPUTE GAIN-LOSS = MARKET-VAL - COST-BASE

           MOVE COST-BASE TO RPT-BASE
           MOVE MARKET-VAL TO RPT-MARKET
           MOVE GAIN-LOSS TO RPT-GAIN

           WRITE REPORT-LINE FROM REPORT-DETAIL
           ADD 1 TO WRITE-COUNT.

       303-SEARCH-STOCK-TABLE.
           CONTINUE.

       END PROGRAM Project3-3.
