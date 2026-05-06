       IDENTIFICATION DIVISION.
       PROGRAM-ID. FXTRIANG.
      ******************************************************************
      *  FXTRIANG  -  FX TRIANGULATION THROUGH USD                     *
      *                                                                *
      *  CONVERTS L-AMT FROM L-FROM-CCY TO L-TO-CCY USING THE DAILY    *
      *  FX RATE TABLE (BASE = USD).  IF EITHER SIDE IS USD THE        *
      *  CONVERSION IS DIRECT; OTHERWISE THE AMOUNT IS CONVERTED VIA   *
      *  USD AS THE TRIANGULATION CCY.                                 *
      *                                                                *
      *  NOTE:  RATE STORED IN FX_RATE IS  CCY PER 1 USD.              *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT FX-FILE ASSIGN TO FXFILE
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS RANDOM
                  RECORD KEY   IS FX-K
                  STATUS       IS WS-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  FX-FILE.
       01  FX-K.
           05  FX-K-DT                  PIC 9(08).
           05  FX-K-CCY                 PIC X(03).
           COPY FXRATE.

       WORKING-STORAGE SECTION.
       01  WS-FS                        PIC X(02).
       01  WS-RATE-FROM                 PIC S9(05)V9(09) COMP-3.
       01  WS-RATE-TO                   PIC S9(05)V9(09) COMP-3.
       01  WS-USD-AMT                   PIC S9(13)V9(04) COMP-3.

       LINKAGE SECTION.
       01  L-AS-OF-DT                   PIC 9(08).
       01  L-FROM-CCY                   PIC X(03).
       01  L-TO-CCY                     PIC X(03).
       01  L-AMT-IN                     PIC S9(13)V99 COMP-3.
       01  L-AMT-OUT                    PIC S9(13)V99 COMP-3.
       01  L-RC                         PIC S9(04) COMP.

       PROCEDURE DIVISION USING L-AS-OF-DT L-FROM-CCY L-TO-CCY
                                L-AMT-IN L-AMT-OUT L-RC.
           OPEN INPUT FX-FILE
           MOVE ZERO TO L-RC

           IF L-FROM-CCY = L-TO-CCY
               MOVE L-AMT-IN TO L-AMT-OUT
               GO TO FX-EXIT
           END-IF

      *    LOOK UP FROM-CCY RATE (USD -> FROM)
           IF L-FROM-CCY = 'USD'
               MOVE 1 TO WS-RATE-FROM
           ELSE
               MOVE L-AS-OF-DT TO FX-K-DT
               MOVE L-FROM-CCY TO FX-K-CCY
               READ FX-FILE
               IF WS-FS NOT = '00'
                   MOVE -1 TO L-RC
                   GO TO FX-EXIT
               END-IF
               MOVE FX-MID-RATE TO WS-RATE-FROM
           END-IF

      *    LOOK UP TO-CCY RATE (USD -> TO)
           IF L-TO-CCY = 'USD'
               MOVE 1 TO WS-RATE-TO
           ELSE
               MOVE L-AS-OF-DT TO FX-K-DT
               MOVE L-TO-CCY TO FX-K-CCY
               READ FX-FILE
               IF WS-FS NOT = '00'
                   MOVE -1 TO L-RC
                   GO TO FX-EXIT
               END-IF
               MOVE FX-MID-RATE TO WS-RATE-TO
           END-IF

      *    CONVERT FROM-CCY -> USD -> TO-CCY
      *    USD-AMT = AMT-IN * RATE-FROM   (FROM IS PRICE OF USD IN
      *                                     UNITS OF FROM-CCY)
      *    AMT-OUT = USD-AMT * RATE-TO
           COMPUTE WS-USD-AMT = L-AMT-IN * WS-RATE-FROM
           COMPUTE L-AMT-OUT ROUNDED = WS-USD-AMT * WS-RATE-TO

       FX-EXIT.
           CLOSE FX-FILE
           GOBACK.
