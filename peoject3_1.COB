      ******************************************************************
      * Author: GROUP
      * Date: 07 April 2025
      * Purpose: Convert the portfolio file to an
      *          indexed sequential file
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. Project3-1.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PORTFOLIO-FILE-IN ASSIGN TO "../PORTFOLIO.TXT"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS FILE-STATUS-IN.
           SELECT PORTFOLIO-FILE-OUT ASSIGN TO "../PORTFOLIO.DAT"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS SEQUENTIAL
               RECORD KEY IS PORTFOLIO-SYMBOL
               FILE STATUS IS FILE-STATUS-OUT.

       DATA DIVISION.
       FILE SECTION.
       FD  PORTFOLIO-FILE-IN.
       01  PORTFOLIO-RECORD-IN.
           05  PORTFOLIO-SYMBOL-IN PIC X(7).
           05  NUM-SHARES-IN       PIC 9(5).
           05  AVG-COST-IN         PIC 9(4)V99.
       FD  PORTFOLIO-FILE-OUT.
       01  PORTFOLIO-RECORD.
           05  PORTFOLIO-SYMBOL    PIC X(7).
           05  NUM-SHARES          PIC 9(5).
           05  AVG-COST            PIC 9(4)V99.

       WORKING-STORAGE SECTION.
       01  MY-FIELDS.
           05  EOF-FLAG            PIC A VALUE "N".
           05  READ-COUNT          PIC 9(5) VALUE 0.
           05  WRITE-COUNT         PIC 9(5) VALUE 0.
           05  DISPLAY-READ        PIC ZZZZ9.
           05  DISPLAY-WRITE       PIC ZZZZ9.
           05  FILE-STATUS-IN      PIC X(2).
           05  FILE-STATUS-OUT     PIC X(2).

       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
           PERFORM 201-INITIALIZE
           PERFORM 202-PROCESS-FILE
           PERFORM 203-TERMINATE
           STOP RUN.

       201-INITIALIZE.
           OPEN INPUT PORTFOLIO-FILE-IN
           IF FILE-STATUS-IN NOT = "00"
               DISPLAY "Error opening PORTFOLIO.TXT: " FILE-STATUS-IN
               STOP RUN
           END-IF
           OPEN OUTPUT PORTFOLIO-FILE-OUT
           IF FILE-STATUS-OUT NOT = "00"
               DISPLAY "Error opening PORTFOLIO.DAT: " FILE-STATUS-OUT
               STOP RUN
           END-IF.

       202-PROCESS-FILE.
           READ PORTFOLIO-FILE-IN
               AT END
                   MOVE "Y" TO EOF-FLAG
               NOT AT END
                   ADD 1 TO READ-COUNT
                   MOVE PORTFOLIO-RECORD-IN TO PORTFOLIO-RECORD
                   WRITE PORTFOLIO-RECORD
                       INVALID KEY
                           DISPLAY "Error writing " PORTFOLIO-SYMBOL
                                   " Status: " FILE-STATUS-OUT
                       NOT INVALID KEY
                           ADD 1 TO WRITE-COUNT
                   END-WRITE
           END-READ
           IF EOF-FLAG = "N"
               PERFORM 202-PROCESS-FILE
           END-IF.

       203-TERMINATE.
           MOVE READ-COUNT TO DISPLAY-READ
           MOVE WRITE-COUNT TO DISPLAY-WRITE
           DISPLAY "Records read from PORTFOLIO.TXT: " DISPLAY-READ
           DISPLAY "Records written to PORTFOLIO.DAT: " DISPLAY-WRITE
           CLOSE PORTFOLIO-FILE-IN
           IF FILE-STATUS-IN NOT = "00"
               DISPLAY "Error closing PORTFOLIO.TXT: " FILE-STATUS-IN
           END-IF
           CLOSE PORTFOLIO-FILE-OUT
           IF FILE-STATUS-OUT NOT = "00"
               DISPLAY "Error closing PORTFOLIO.DAT: " FILE-STATUS-OUT
           END-IF.

       END PROGRAM Project3-1.
