       IDENTIFICATION DIVISION.
       PROGRAM-ID. PRMCOMM03.
      ******************************************************************
      *  PRMCOMM03  -  PRODUCER COMMISSION CALCULATION                 *
      *                                                                *
      *  COMPUTES EARNED COMMISSION FOR THE BILLING DAY:               *
      *                                                                *
      *      BASE COMMISSION  = WRITTEN-PREM * NEW-OR-RNW-PCT          *
      *      OVERRIDE         = WRITTEN-PREM * OVRD-PCT  (SUB-PRD ONLY)*
      *      CONTINGENT       = ANNUAL-EARNED * MARGINAL-TIER-PCT       *
      *                                                                *
      *  MOD-SEQ = 0 IS NEW-BUSINESS; > 0 IS RENEWAL OR ENDORSEMENT    *
      *  (CARRIES THE NEW-BUSINESS STATUS FROM THE PRIOR MOD).         *
      *                                                                *
      *  RATES IN PRD_RATE ARE BASIS POINTS (10000 BPS = 100%).        *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PRM-IN  ASSIGN TO PRMIN
                  ORGANIZATION IS SEQUENTIAL.
           SELECT RATE-DA ASSIGN TO RATEDA
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS DYNAMIC
                  RECORD KEY   IS PRD-RATE-KEY
                  STATUS       IS WS-FS.
           SELECT COMM-OUT ASSIGN TO COMMOUT
                  ORGANIZATION IS SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  PRM-IN.
           COPY PRMMAST.
       FD  RATE-DA.
           COPY PRDCRRC.
       FD  COMM-OUT.
       01  COMM-OUT-REC.
           05  CO-COMPANY               PIC X(03).
           05  CO-PRD-CD                PIC X(08).
           05  CO-POLICY-NO             PIC X(15).
           05  CO-MOD-SEQ               PIC 9(03).
           05  CO-LOB                   PIC X(04).
           05  CO-STATE                 PIC X(02).
           05  CO-CCY                   PIC X(03).
           05  CO-COMM-TYPE             PIC X(01).
               88  CO-T-NEW             VALUE 'N'.
               88  CO-T-RNW             VALUE 'R'.
               88  CO-T-OVRD            VALUE 'O'.
               88  CO-T-CONTG           VALUE 'C'.
               88  CO-T-CHGBK           VALUE 'B'.
           05  CO-EARN-DT               PIC 9(08).
           05  CO-AMT                   PIC S9(11)V99 COMP-3.
           05  FILLER                   PIC X(20).

       WORKING-STORAGE SECTION.
       01  WS-FS                        PIC X(02).
       01  WS-EOF                       PIC X VALUE 'N'.
           88  END-OF-FILE              VALUE 'Y'.

       01  WS-NEW-RATE                  PIC S9(05)V9(04) COMP-3.
       01  WS-RNW-RATE                  PIC S9(05)V9(04) COMP-3.
       01  WS-OVR-RATE                  PIC S9(05)V9(04) COMP-3.
       01  WS-COMM-AMT                  PIC S9(11)V99    COMP-3.
       01  WS-OVR-AMT                   PIC S9(11)V99    COMP-3.

       01  WS-TIER-IX                   PIC 9(02).
       01  WS-TIER-LOWER                PIC S9(11)V99    COMP-3.
       01  WS-TIER-UPPER                PIC S9(11)V99    COMP-3.
       01  WS-TIER-PCT                  PIC S9(05)V9(04) COMP-3.
       01  WS-EARNED-YTD                PIC S9(11)V99    COMP-3.
       01  WS-CONTG-AMT                 PIC S9(11)V99    COMP-3.

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN INPUT  PRM-IN
                       RATE-DA
                OUTPUT COMM-OUT
           PERFORM 1000-READ
           PERFORM UNTIL END-OF-FILE
               PERFORM 2000-PROCESS
               PERFORM 1000-READ
           END-PERFORM
           CLOSE PRM-IN RATE-DA COMM-OUT
           GOBACK.

       1000-READ.
           READ PRM-IN
               AT END SET END-OF-FILE TO TRUE
           END-READ.

      ******************************************************************
      *  2000-PROCESS                                                  *
      *  LOAD THE PRODUCER RATE CARD EFFECTIVE AT THE POLICY EFFECTIVE *
      *  DATE, COMPUTE BASE / OVERRIDE / CONTINGENT, WRITE TO LEDGER.  *
      ******************************************************************
       2000-PROCESS.
           MOVE PRM-PRODUCER-CD TO PRD-R-CD
           MOVE PRM-LOB-CD      TO PRD-R-LOB
           MOVE PRM-STATE-CD    TO PRD-R-STATE
           MOVE PRM-EFF-DT      TO PRD-R-EFF-DT
           START RATE-DA KEY <= PRD-RATE-KEY
           IF WS-FS NOT = '00'
               DISPLAY 'PRMCOMM03: NO RATE FOR ' PRM-PRODUCER-CD
               EXIT PARAGRAPH
           END-IF
           READ RATE-DA

           COMPUTE WS-NEW-RATE = PRD-R-NEW-PCT-BPS / 10000
           COMPUTE WS-RNW-RATE = PRD-R-RNW-PCT-BPS / 10000
           COMPUTE WS-OVR-RATE = PRD-R-OVRD-PCT-BPS / 10000

      *    NEW-BUSINESS VS RENEWAL
           IF PRM-MOD-SEQ = 0
               COMPUTE WS-COMM-AMT ROUNDED =
                       PRM-WRITTEN-PREM * WS-NEW-RATE
               MOVE 'N' TO CO-COMM-TYPE
           ELSE
               COMPUTE WS-COMM-AMT ROUNDED =
                       PRM-WRITTEN-PREM * WS-RNW-RATE
               MOVE 'R' TO CO-COMM-TYPE
           END-IF

           PERFORM 9000-WRITE-COMM

      *    OVERRIDE FOR SUB-PRODUCER, IF ANY
           IF PRM-SUB-PRODUCER-CD NOT = SPACES
              AND PRM-SUB-PRODUCER-CD NOT = LOW-VALUES
               COMPUTE WS-OVR-AMT ROUNDED =
                       PRM-WRITTEN-PREM * WS-OVR-RATE
               MOVE WS-OVR-AMT          TO WS-COMM-AMT
               MOVE 'O'                 TO CO-COMM-TYPE
               MOVE PRM-SUB-PRODUCER-CD TO CO-PRD-CD
               PERFORM 9000-WRITE-COMM
               MOVE PRM-PRODUCER-CD     TO CO-PRD-CD
           END-IF

      *    CONTINGENT (PROFIT-SHARING) - APPLIED TO YEAR-TO-DATE
      *    EARNED PREMIUM USING THE MARGINAL TIER TABLE.
      *    THE COMPUTATION WALKS THE TIERS, APPLYING EACH MARGINAL
      *    RATE TO THE PORTION OF EARNED-YTD THAT FALLS WITHIN ITS
      *    BAND, AND ACCUMULATES INTO WS-CONTG-AMT.
           MOVE PRM-EARNED-PREM TO WS-EARNED-YTD
           MOVE ZERO            TO WS-CONTG-AMT
           PERFORM VARYING WS-TIER-IX FROM 1 BY 1
                   UNTIL WS-TIER-IX > PRD-R-TIER-CT
               IF PRD-R-T-LOWER (WS-TIER-IX) <= WS-EARNED-YTD
                   COMPUTE WS-TIER-PCT =
                           PRD-R-T-PCT-BPS (WS-TIER-IX) / 10000
                   COMPUTE WS-CONTG-AMT = WS-CONTG-AMT
                          + WS-EARNED-YTD * WS-TIER-PCT
               END-IF
           END-PERFORM
           IF WS-CONTG-AMT > 0
               MOVE WS-CONTG-AMT TO WS-COMM-AMT
               MOVE 'C'          TO CO-COMM-TYPE
               PERFORM 9000-WRITE-COMM
           END-IF

      *    CHARGEBACK ON CANCELLATION:  REVERSE COMMISSION ON THE
      *    UNEARNED PORTION.
           IF PRM-STAT-CANCELLED
               COMPUTE WS-COMM-AMT ROUNDED =
                       PRM-UNEARN-PREM * WS-NEW-RATE * (-1)
               MOVE 'B' TO CO-COMM-TYPE
               PERFORM 9000-WRITE-COMM
           END-IF
           .

       9000-WRITE-COMM.
           MOVE PRM-COMPANY-CD     TO CO-COMPANY
           MOVE PRM-PRODUCER-CD    TO CO-PRD-CD
           MOVE PRM-POLICY-NO      TO CO-POLICY-NO
           MOVE PRM-MOD-SEQ        TO CO-MOD-SEQ
           MOVE PRM-LOB-CD         TO CO-LOB
           MOVE PRM-STATE-CD       TO CO-STATE
           MOVE PRM-CCY-CD         TO CO-CCY
           MOVE PRM-EFF-DT         TO CO-EARN-DT
           MOVE WS-COMM-AMT        TO CO-AMT
           WRITE COMM-OUT-REC
           .
