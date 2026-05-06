       IDENTIFICATION DIVISION.
       PROGRAM-ID. PRORATE.
      ******************************************************************
      *  PRORATE  -  PREMIUM PRO-RATA AND SHORT-RATE CALCULATION       *
      *                                                                *
      *  PRORATE-CALC  COMPUTES                                        *
      *      EARNED   = WRITTEN * (DAYS-ELAPSED  / DAYS-IN-TERM)       *
      *      UNEARNED = WRITTEN * (DAYS-REMAIN   / DAYS-IN-TERM)       *
      *  USING ACTUAL-DAYS BETWEEN POLICY EFFECTIVE AND CANCEL DATES.  *
      *                                                                *
      *  SHORT-RATE-CALC APPLIES THE STATE SHORT-RATE TABLE FACTOR     *
      *  (SUPPLIED IN PRM-SHORT-RATE-PCT) AS A PENALTY ON THE          *
      *  UNEARNED PORTION FOR INSURED-REQUESTED CANCELLATIONS.         *
      ******************************************************************
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.

       01  WS-DAYS-TERM                 PIC S9(09) COMP.
       01  WS-DAYS-ELAPSED              PIC S9(09) COMP.
       01  WS-DAYS-REMAIN               PIC S9(09) COMP.
       01  WS-FRAC                      PIC S9(03)V9(09) COMP-3.
       01  WS-PENALTY                   PIC S9(11)V99    COMP-3.

       LINKAGE SECTION.
       01  L-EFF-DT                     PIC 9(08).
       01  L-EXP-DT                     PIC 9(08).
       01  L-CXL-DT                     PIC 9(08).
       01  L-WRITTEN                    PIC S9(11)V99 COMP-3.
       01  L-EARNED                     PIC S9(11)V99 COMP-3.
       01  L-UNEARNED                   PIC S9(11)V99 COMP-3.
       01  L-SR-PCT                     PIC S9(03)V9(04) COMP-3.

       PROCEDURE DIVISION.
           DISPLAY 'PRORATE: NO ENTRY GIVEN'
           GOBACK.

      ******************************************************************
      *  PRORATE-CALC                                                  *
      *      DAYS-IN-TERM = (EXP - EFF)                                *
      *      DAYS-ELAPSED = (CXL - EFF)                                *
      *      DAYS-REMAIN  = (EXP - CXL)                                *
      *  ALL ACTUAL-DAY COUNTS, EXCLUSIVE OF END.  EFFECTIVE 12:01 AM. *
      ******************************************************************
       ENTRY 'PRORATE-CALC'
             USING L-EFF-DT L-EXP-DT L-CXL-DT
                   L-WRITTEN L-EARNED L-UNEARNED.

           CALL 'DTUTIL' USING BY CONTENT 'DT-DAYS-ACTUAL'
                                L-EFF-DT L-EXP-DT WS-DAYS-TERM
           CALL 'DT-DAYS-ACTUAL' USING L-EFF-DT L-EXP-DT WS-DAYS-TERM
           CALL 'DT-DAYS-ACTUAL' USING L-EFF-DT L-CXL-DT
                                       WS-DAYS-ELAPSED

           IF WS-DAYS-TERM <= 0
               MOVE ZERO TO L-EARNED
               MOVE L-WRITTEN TO L-UNEARNED
               GOBACK
           END-IF

      *    GUARD AGAINST CANCEL > EXP
           IF WS-DAYS-ELAPSED > WS-DAYS-TERM
               MOVE WS-DAYS-TERM TO WS-DAYS-ELAPSED
           END-IF
           COMPUTE WS-DAYS-REMAIN = WS-DAYS-TERM - WS-DAYS-ELAPSED

           COMPUTE WS-FRAC = WS-DAYS-ELAPSED / WS-DAYS-TERM
           COMPUTE L-EARNED ROUNDED = L-WRITTEN * WS-FRAC
           COMPUTE L-UNEARNED = L-WRITTEN - L-EARNED
           GOBACK.

      ******************************************************************
      *  SHORT-RATE-CALC                                               *
      *  RETURNS UNEARNED REDUCED BY THE STATE PENALTY FACTOR.         *
      *  L-SR-PCT EXPRESSED AS V9(04), E.G. 0.1000 = 10% PENALTY.      *
      ******************************************************************
       ENTRY 'SHORT-RATE-CALC' USING L-UNEARNED L-SR-PCT L-EARNED.
           COMPUTE WS-PENALTY ROUNDED = L-UNEARNED * L-SR-PCT
      *    PENALTY MOVES FROM UNEARNED INTO EARNED (CARRIER RETAINS)
           ADD WS-PENALTY TO L-EARNED
           SUBTRACT WS-PENALTY FROM L-UNEARNED
           GOBACK.
