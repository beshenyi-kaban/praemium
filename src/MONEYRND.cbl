       IDENTIFICATION DIVISION.
       PROGRAM-ID. MONEYRND.
      ******************************************************************
      *  MONEYRND  -  MONEY ROUNDING UTILITY                           *
      *                                                                *
      *  ENTRY POINTS                                                  *
      *  ----------------------------------------------------------    *
      *  MR-BANKERS    BANKER'S ROUNDING (HALF TO EVEN), 2 DP          *
      *  MR-HALF-UP    HALF AWAY FROM ZERO, 2 DP                       *
      *  MR-HALF-DOWN  HALF TOWARD ZERO, 2 DP                          *
      *  MR-TRUNC      TRUNCATE TO 2 DP                                *
      *                                                                *
      *  ALL INPUTS PIC S9(11)V9(04) COMP-3 (4-DP WORKING PRECISION).  *
      *  OUTPUT PIC S9(11)V99 COMP-3.                                  *
      ******************************************************************
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.

       01  WS-WORK-1                    PIC S9(13)V9(04) COMP-3.
       01  WS-WORK-2                    PIC S9(13)V9(04) COMP-3.
       01  WS-INT-PART                  PIC S9(13)V99    COMP-3.
       01  WS-FRAC-PART                 PIC S9(05)V9(04) COMP-3.
       01  WS-INT-LAST-DIG              PIC 9(01).
       01  WS-FRAC-AS-INT               PIC S9(05)       COMP-3.
       01  WS-SIGN                      PIC S9(01)       COMP.

       LINKAGE SECTION.
       01  L-IN                         PIC S9(11)V9(04) COMP-3.
       01  L-OUT                        PIC S9(11)V99    COMP-3.

       PROCEDURE DIVISION.
           DISPLAY 'MONEYRND: NO ENTRY GIVEN'
           GOBACK.

      ******************************************************************
      *  MR-BANKERS  -  BANKER'S ROUNDING (HALF TO EVEN)               *
      *  IF FRAC = .005 EXACTLY: ROUND TO NEAREST EVEN HUNDREDTH.      *
      *  ELSE: ROUND HALF AWAY FROM ZERO.                              *
      ******************************************************************
       ENTRY 'MR-BANKERS' USING L-IN L-OUT.
           MOVE L-IN TO WS-WORK-1

      *    SCALE FRACTION TO INTEGER (LAST 2 OF 4 DP)
           COMPUTE WS-FRAC-AS-INT =
                   (WS-WORK-1 * 10000) - (FUNCTION INTEGER(WS-WORK-1)
                                          * 10000)

      *    LAST DIGIT OF THE INTEGER PORTION (CENTS) FOR EVEN-CHECK
           COMPUTE WS-INT-PART = FUNCTION INTEGER-PART(WS-WORK-1 * 100)
                              / 100
           COMPUTE WS-INT-LAST-DIG =
                   FUNCTION MOD(FUNCTION INTEGER(WS-WORK-1 * 100) 10)

           IF WS-FRAC-AS-INT = 50
               IF FUNCTION MOD(WS-INT-LAST-DIG 2) = 0
                   MOVE WS-INT-PART TO L-OUT
               ELSE
                   COMPUTE L-OUT = WS-INT-PART + 0.01
               END-IF
           ELSE
               COMPUTE L-OUT ROUNDED = WS-WORK-1
           END-IF
           GOBACK.

      ******************************************************************
      *  MR-HALF-UP  -  HALF AWAY FROM ZERO (DEFAULT FOR US INSURANCE) *
      ******************************************************************
       ENTRY 'MR-HALF-UP' USING L-IN L-OUT.
           COMPUTE L-OUT ROUNDED = L-IN
           GOBACK.

      ******************************************************************
      *  MR-HALF-DOWN  -  HALF TOWARD ZERO                             *
      ******************************************************************
       ENTRY 'MR-HALF-DOWN' USING L-IN L-OUT.
           IF L-IN >= 0
               COMPUTE L-OUT = FUNCTION INTEGER(L-IN * 100 + 0.5) / 100
           ELSE
               COMPUTE L-OUT = FUNCTION INTEGER(L-IN * 100 - 0.5) / 100
           END-IF
           GOBACK.

      ******************************************************************
      *  MR-TRUNC  -  TRUNCATE TO 2 DP                                 *
      ******************************************************************
       ENTRY 'MR-TRUNC' USING L-IN L-OUT.
           COMPUTE L-OUT = FUNCTION INTEGER-PART(L-IN * 100) / 100
           GOBACK.
