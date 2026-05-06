       IDENTIFICATION DIVISION.
       PROGRAM-ID. DTUTIL.
      ******************************************************************
      *  DTUTIL  -  DATE ARITHMETIC                                    *
      *                                                                *
      *  ENTRY POINTS                                                  *
      *  ----------------------------------------------------------    *
      *  DT-DAYS-ACTUAL    ACTUAL DAY-COUNT (D2 - D1, INCLUSIVE START) *
      *  DT-DAYS-30-360    30/360 ISDA (BOND BASIS)                    *
      *  DT-DAYS-ACT-360   ACTUAL/360 (MONEY-MARKET BASIS)             *
      *  DT-ADD-DAYS       ADD N DAYS TO YYYYMMDD                      *
      *  DT-IS-LEAP        TRUE/FALSE FOR YEAR                         *
      *  DT-DAY-OF-WEEK    1=SUN .. 7=SAT (ZELLER)                     *
      *                                                                *
      *  ALL DATES ARE PIC 9(08) - YYYYMMDD GREGORIAN.                 *
      ******************************************************************
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.

       01  WS-DATE-1.
           05  WS-D1-YR                 PIC 9(04).
           05  WS-D1-MO                 PIC 9(02).
           05  WS-D1-DY                 PIC 9(02).
       01  WS-DATE-2.
           05  WS-D2-YR                 PIC 9(04).
           05  WS-D2-MO                 PIC 9(02).
           05  WS-D2-DY                 PIC 9(02).

       01  WS-INT-DT-1                  PIC S9(09) COMP.
       01  WS-INT-DT-2                  PIC S9(09) COMP.
       01  WS-DAYS-OUT                  PIC S9(09) COMP.
       01  WS-LEAP-FLAG                 PIC X.
           88  IS-LEAP                  VALUE 'Y'.

       01  WS-D30-Y1                    PIC S9(09) COMP.
       01  WS-D30-Y2                    PIC S9(09) COMP.
       01  WS-D30-M1                    PIC S9(09) COMP.
       01  WS-D30-M2                    PIC S9(09) COMP.
       01  WS-D30-DD1                   PIC S9(09) COMP.
       01  WS-D30-DD2                   PIC S9(09) COMP.

       LINKAGE SECTION.
       01  L-DATE-1                     PIC 9(08).
       01  L-DATE-2                     PIC 9(08).
       01  L-DAYS                       PIC S9(09) COMP.
       01  L-ADD-N                      PIC S9(09) COMP.
       01  L-OUT-DATE                   PIC 9(08).
       01  L-YEAR                       PIC 9(04).
       01  L-DOW                        PIC 9(01).
       01  L-FLAG                       PIC X.

       PROCEDURE DIVISION.
      *    DEFAULT ENTRY -- SHOULD NOT BE CALLED DIRECTLY
           DISPLAY 'DTUTIL: NO ENTRY POINT GIVEN'.
           GOBACK.

      ******************************************************************
      *  DT-DAYS-ACTUAL                                                *
      *  RETURNS L-DAYS = (L-DATE-2 - L-DATE-1) IN ACTUAL DAYS.        *
      *  USES INTRINSIC INTEGER-OF-DATE.                               *
      ******************************************************************
       ENTRY 'DT-DAYS-ACTUAL' USING L-DATE-1 L-DATE-2 L-DAYS.
           COMPUTE WS-INT-DT-1 = FUNCTION INTEGER-OF-DATE(L-DATE-1)
           COMPUTE WS-INT-DT-2 = FUNCTION INTEGER-OF-DATE(L-DATE-2)
      *    INCLUSIVE OF START DATE, EXCLUSIVE OF END DATE
           COMPUTE L-DAYS = WS-INT-DT-2 - WS-INT-DT-1 + 1
           GOBACK.

      ******************************************************************
      *  DT-DAYS-30-360 (ISDA / 30/360 BOND BASIS)                     *
      *      DAYS = 360*(Y2-Y1) + 30*(M2-M1) + (D2-D1)                 *
      *  WITH ADJUSTMENT: IF D1=31 THEN D1=30; IF D2=31 AND D1>=30,    *
      *  THEN D2=30.                                                   *
      ******************************************************************
       ENTRY 'DT-DAYS-30-360' USING L-DATE-1 L-DATE-2 L-DAYS.
           MOVE L-DATE-1 TO WS-DATE-1
           MOVE L-DATE-2 TO WS-DATE-2
           COMPUTE WS-D30-Y1 = WS-D1-YR
           COMPUTE WS-D30-Y2 = WS-D2-YR
           COMPUTE WS-D30-M1 = WS-D1-MO
           COMPUTE WS-D30-M2 = WS-D2-MO
           COMPUTE WS-D30-DD1 = WS-D1-DY
           COMPUTE WS-D30-DD2 = WS-D2-DY
           IF WS-D30-DD1 = 31
               MOVE 30 TO WS-D30-DD1
           END-IF
           IF WS-D30-DD2 = 31 AND WS-D30-DD1 > 30
               MOVE 30 TO WS-D30-DD2
           END-IF
           COMPUTE L-DAYS =
                360 * (WS-D30-Y2 - WS-D30-Y1)
              + 30  * (WS-D30-M2 - WS-D30-M1)
              + (WS-D30-DD2 - WS-D30-DD1)
           GOBACK.

      ******************************************************************
      *  DT-DAYS-ACT-360 - ACTUAL DAYS, RETURNED AS-IS.  CALLER MAY    *
      *  DIVIDE BY 360 FOR YEAR-FRACTION.                              *
      ******************************************************************
       ENTRY 'DT-DAYS-ACT-360' USING L-DATE-1 L-DATE-2 L-DAYS.
           COMPUTE WS-INT-DT-1 = FUNCTION INTEGER-OF-DATE(L-DATE-1)
           COMPUTE WS-INT-DT-2 = FUNCTION INTEGER-OF-DATE(L-DATE-2)
           COMPUTE L-DAYS = WS-INT-DT-2 - WS-INT-DT-1
           GOBACK.

      ******************************************************************
      *  DT-ADD-DAYS  -  L-OUT-DATE = L-DATE-1 + L-ADD-N                *
      ******************************************************************
       ENTRY 'DT-ADD-DAYS' USING L-DATE-1 L-ADD-N L-OUT-DATE.
           COMPUTE WS-INT-DT-1 = FUNCTION INTEGER-OF-DATE(L-DATE-1)
                               + L-ADD-N
           COMPUTE L-OUT-DATE = FUNCTION DATE-OF-INTEGER(WS-INT-DT-1)
           GOBACK.

      ******************************************************************
      *  DT-IS-LEAP - GREGORIAN LEAP YEAR (DIV BY 4, NOT 100, OR 400)  *
      ******************************************************************
       ENTRY 'DT-IS-LEAP' USING L-YEAR L-FLAG.
           IF FUNCTION MOD(L-YEAR 400) = 0
               MOVE 'Y' TO L-FLAG
           ELSE IF FUNCTION MOD(L-YEAR 4) = 0
               MOVE 'Y' TO L-FLAG
           ELSE
               MOVE 'N' TO L-FLAG
           END-IF
           GOBACK.

      ******************************************************************
      *  DT-DAY-OF-WEEK  (1 = SUNDAY .. 7 = SATURDAY)                  *
      ******************************************************************
       ENTRY 'DT-DAY-OF-WEEK' USING L-DATE-1 L-DOW.
           COMPUTE WS-INT-DT-1 = FUNCTION INTEGER-OF-DATE(L-DATE-1)
      *    INTEGER-OF-DATE BASE: 1601-01-01 = 1, A MONDAY.  ADD 1 TO
      *    SHIFT TO SUNDAY-BASED WEEK.
           COMPUTE L-DOW = FUNCTION MOD(WS-INT-DT-1 + 1, 7) + 1
           GOBACK.
