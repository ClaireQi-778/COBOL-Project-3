      ******************************************************************
      * Author: GROUP
      * Date: 07 April 2025
      * Purpose: Update the indexed sequential portfolio file with
      *          interactive transactions
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID.Project3-2.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT STOCK-FILE-IN ASSIGN TO "../STOCKS.TXT"
               ORGANIZATION IS LINE SEQUENTIAL.

           SELECT PORTFOLIO-FILE-IN ASSIGN TO "../PORTFOLIO.DAT"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS RANDOM
               RECORD KEY IS PORTFOLIO-SYMBOL.

       DATA DIVISION.
       FILE SECTION.
       FD STOCK-FILE-IN.
       01 STOCK-RECORD.
           05 STOCK-SYMBOL PIC X(7).
           05 STOCK-NAME PIC X(25).
           05 CLOSING-PRICING PIC 9(4)V99.


       FD PORTFOLIO-FILE-IN.
       01 PORTFOLIO-RECORD.
           05 PORTFOLIO-SYMBOL PIC X(7).
           05 NUM-SHARES PIC 9(5).
           05 AVG-COST PIC 9(4)V99.

       WORKING-STORAGE SECTION.
       01 MY-FIELDS.
           05 FOUND-FLAG PIC A.
           05 PORT-FOUND-FLAG PIC A.
           05 EOF-FLAG PIC A.
           05 SUB-1 PIC 9(2).
           05 STOCK-SYM-WS PIC X(7).
           05 STOCK-NAME-WS PIC X(25).
           05 CLOSING-PRICING-WS PIC 9(4)V99.
           05 NUM-SHARES-PURCHASE-WS PIC 9(3).
           05 STOCK-TABLE OCCURS 20 TIMES.
               10 STOCK-SYMBOL-TBL PIC X(7).
               10 STOCK-NAME-TBL PIC X(25).
               10 CLOSING-PRICING-TBL PIC 9(4)V99.
           05 PORTFOLIO-REC-WS.
               10 PORTFOLIO-SYMBOL-WS PIC X(7).
               10 NUM-SHARES-WS PIC 9(5).
               10 AVG-COST-WS PIC 9(4)V99.

       SCREEN SECTION.
       01 STOCK-BUY-SCREEN.
           05 VALUE "BUY STOCK" LINE 1 COL 35 BLANK SCREEN.
           05 VALUE "STOCK SYMBOL" LINE 3 COL 10.
           05 STOCK-SYM-IN LINE 3 COL 25
               PIC X(7) TO STOCK-SYM-WS.

       01 STOCK-CONFIRM-SCREEN.
           05 VALUE "CONFIRM STOCK" LINE 1 COL 35 BLANK SCREEN.
           05 VALUE "STOCK SYMBOL" LINE 3 COL 10.
           05 STOCK-SYM-IN LINE 3 COL 25
               PIC X(7) FROM STOCK-SYM-WS.
           05 VALUE "STOCK NAME" LINE 5 COL 10.
           05 STOCK-NAME-IN LINE 5 COL 25
               PIC X(25) FROM STOCK-NAME-WS.
           05 VALUE "STOCK PRICE" LINE 7 COL 10.
           05 STOCK-PRICE-IN LINE 7 COL 25
               PIC  9(4)V99 FROM CLOSING-PRICING-WS.
           05 VALUE "# SHARES" LINE 9 COL 10.
           05 STOCK-NUM-IN LINE 9 COL 25
               PIC 9(4)V99 TO NUM-SHARES-PURCHASE-WS.

       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
           PERFORM 201-INITIALIZE.
           PERFORM 202-SEARCH-STOCK.
           PERFORM 203-BUY-STOCK.
           PERFORM 205-TERMINATE.
            STOP RUN.

       201-INITIALIZE.
           PERFORM 301-OPEN-FILES.
           PERFORM 302-LOAD-STOCK-TABLE VARYING SUB-1 FROM 1 BY 1 UNTIL
               SUB-1 >20 OR EOF-FLAG="Y".

       202-SEARCH-STOCK.
           ACCEPT STOCK-BUY-SCREEN.
           PERFORM 305-SEARCH-STOCK-TABLE VARYING SUB-1 FROM 1 BY 1
               UNTIL FOUND-FLAG="Y" OR SUB-1 >20.
           IF FOUND-FLAG="Y"
               ACCEPT STOCK-CONFIRM-SCREEN
           ELSE
               DISPLAY "STOCK NOT FOUND"
           END-IF.


       203-BUY-STOCK.
           PERFORM 303-SEARCH-PORTFOLIO.
           IF PORT-FOUND-FLAG="Y"
                   PERFORM 304-UPDATE-PORTFOLIO
           ELSE
               PERFORM 306-ADD-TO-PORTFOLIO
           END-IF.

       205-TERMINATE.
           CLOSE PORTFOLIO-FILE-IN STOCK-FILE-IN.

       301-OPEN-FILES.
           OPEN INPUT STOCK-FILE-IN.
           OPEN I-O PORTFOLIO-FILE-IN.

       302-LOAD-STOCK-TABLE.
           READ STOCK-FILE-IN
             AT END MOVE "Y" TO EOF-FLAG
              NOT AT END
               MOVE STOCK-RECORD TO STOCK-TABLE(SUB-1).

       303-SEARCH-PORTFOLIO.
           MOVE STOCK-SYM-WS TO PORTFOLIO-SYMBOL.
           READ PORTFOLIO-FILE-IN
              INVALID KEY
               MOVE "N" TO PORT-FOUND-FLAG
              NOT INVALID KEY
                MOVE"Y" TO PORT-FOUND-FLAG.
                MOVE PORTFOLIO-RECORD TO PORTFOLIO-REC-WS.



       304-UPDATE-PORTFOLIO.
           COMPUTE AVG-COST =(NUM-SHARES-WS*AVG-COST-WS+
              NUM-SHARES-PURCHASE-WS*CLOSING-PRICING-WS)/
              (NUM-SHARES-WS+NUM-SHARES-PURCHASE-WS).
           ADD NUM-SHARES-PURCHASE-WS TO NUM-SHARES.
           MOVE STOCK-SYM-WS TO PORTFOLIO-SYMBOL.
           REWRITE PORTFOLIO-RECORD
               INVALID KEY
                 DISPLAY "INVALID KEY PURCHASE INCOMPLETE"
               NOT INVALID KEY
                 DISPLAY "STOCK PURCHASE COMPLETE.".

       305-SEARCH-STOCK-TABLE.
           IF STOCK-SYMBOL-TBL(SUB-1) =STOCK-SYM-WS
                MOVE "Y" TO FOUND-FLAG
                MOVE STOCK-NAME-TBL(SUB-1) TO STOCK-NAME-WS
                MOVE CLOSING-PRICING-TBL(SUB-1) TO CLOSING-PRICING-WS
           END-IF.

       306-ADD-TO-PORTFOLIO.
           MOVE STOCK-SYM-WS TO PORTFOLIO-RECORD.
           MOVE NUM-SHARES-PURCHASE-WS TO NUM-SHARES.
           MOVE CLOSING-PRICING-WS TO AVG-COST.
           WRITE PORTFOLIO-RECORD
               INVALID KEY
                  DISPLAY "INVALID KEY PURCHASE INCOMPLETE"
                NOT INVALID KEY
                 DISPLAY "STOCK PURCHASE COMPLETE.".

       END PROGRAM Project3-2.
