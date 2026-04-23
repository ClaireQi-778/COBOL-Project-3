      ******************************************************************
      * Author: [Your Name]
      * Date: [Current Date]
      * Purpose: Calculate Market Value and Gain/Loss
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CALCULATE-VALUES.
       DATA DIVISION.
       LINKAGE SECTION.
       01  LS-SHARES      PIC 9(5).
       01  LS-PRICE       PIC 9(4)V99.
       01  LS-MARKET      PIC 9(7)V99.
       01  LS-COST-BASE   PIC 9(7)V99.
       01  LS-GAIN        PIC S9(7)V99.

       PROCEDURE DIVISION USING LS-SHARES
                               LS-PRICE
                               LS-MARKET
                               LS-COST-BASE
                               LS-GAIN.
       MAIN-LOGIC.
           COMPUTE LS-MARKET = LS-SHARES * LS-PRICE
           COMPUTE LS-COST-BASE = LS-SHARES * LS-PRICE
           COMPUTE LS-GAIN = LS-MARKET - LS-COST-BASE
           GOBACK.
       END PROGRAM CALCULATE-VALUES.
