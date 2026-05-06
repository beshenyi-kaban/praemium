       IDENTIFICATION DIVISION.
       PROGRAM-ID. PRMGLPST5.
      ******************************************************************
      *  PRMGLPST5  -  GENERAL LEDGER FEED BUILDER                     *
      *                                                                *
      *  CONSUMES THE DAY'S BILL, CASH AND COMMISSION ACTIVITY AND     *
      *  PRODUCES A BALANCED DOUBLE-ENTRY GL FEED IN FBA FORMAT.       *
      *                                                                *
      *  POSTING PATTERN                                               *
      *      BILL ISSUED:    DR  A/R      (1100)                       *
      *                      CR  WRITTEN-PREM (4100)                   *
      *      CASH RCVD:      DR  CASH     (1010)                       *
      *                      CR  A/R      (1100)                       *
      *      COMMISSION:     DR  COMM-EXP (5200)                       *
      *                      CR  COMM-PAY (2200)                       *
      *      WRITE-OFF:      DR  BAD-DEBT (5900)                       *
      *                      CR  A/R      (1100)                       *
      *                                                                *
      *  TOTAL DR MUST EQUAL TOTAL CR PER BATCH.  FX TRANSLATION TO    *
      *  THE COMPANY REPORTING CURRENCY IS DONE VIA FXTRIANG.          *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT TXN-IN  ASSIGN TO TXNIN
                  ORGANIZATION IS SEQUENTIAL.
           SELECT GL-OUT  ASSIGN TO GLOUT
                  ORGANIZATION IS SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  TXN-IN.
       01  TXN-REC.
           05  TX-COMPANY               PIC X(03).
           05  TX-TYPE                  PIC X(02).
               88  TX-BILL              VALUE 'BL'.
               88  TX-CASH              VALUE 'CA'.
               88  TX-COMM              VALUE 'CM'.
               88  TX-WROFF             VALUE 'WO'.
               88  TX-REVERSE           VALUE 'RV'.
           05  TX-EFF-DT                PIC 9(08).
           05  TX-LOB                   PIC X(04).
           05  TX-CCY                   PIC X(03).
           05  TX-AMT                   PIC S9(13)V99 COMP-3.
           05  TX-REF                   PIC X(20).
           05  FILLER                   PIC X(40).
       FD  GL-OUT.
           COPY GLACCT.

       WORKING-STORAGE SECTION.
       01  WS-EOF                       PIC X VALUE 'N'.
           88  END-OF-FILE              VALUE 'Y'.

       01  WS-RPT-CCY                   PIC X(03) VALUE 'USD'.
       01  WS-AMT-RPT                   PIC S9(13)V99 COMP-3.
       01  WS-RC                        PIC S9(04) COMP.
       01  WS-SEQ                       PIC 9(07) COMP VALUE ZERO.
       01  WS-BATCH-NO                  PIC X(10) VALUE 'GLB0000001'.
       01  WS-DR-TOTAL                  PIC S9(13)V99 COMP-3.
       01  WS-CR-TOTAL                  PIC S9(13)V99 COMP-3.

       01  WS-DR-ACCT                   PIC X(10).
       01  WS-CR-ACCT                   PIC X(10).
       01  WS-DESC                      PIC X(40).

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN INPUT TXN-IN OUTPUT GL-OUT
           PERFORM 1000-READ
           PERFORM UNTIL END-OF-FILE
               PERFORM 2000-MAP-AND-WRITE
               PERFORM 1000-READ
           END-PERFORM

           IF WS-DR-TOTAL NOT = WS-CR-TOTAL
               DISPLAY 'PRMGLPST5: BATCH OUT OF BALANCE '
                       WS-DR-TOTAL ' VS ' WS-CR-TOTAL
           END-IF

           CLOSE TXN-IN GL-OUT
           GOBACK.

       1000-READ.
           READ TXN-IN
               AT END SET END-OF-FILE TO TRUE
           END-READ.

       2000-MAP-AND-WRITE.
           EVALUATE TRUE
               WHEN TX-BILL
                   MOVE '1100000000' TO WS-DR-ACCT
                   MOVE '4100000000' TO WS-CR-ACCT
                   MOVE 'BILL ISSUED' TO WS-DESC
               WHEN TX-CASH
                   MOVE '1010000000' TO WS-DR-ACCT
                   MOVE '1100000000' TO WS-CR-ACCT
                   MOVE 'CASH RECEIPT' TO WS-DESC
               WHEN TX-COMM
                   MOVE '5200000000' TO WS-DR-ACCT
                   MOVE '2200000000' TO WS-CR-ACCT
                   MOVE 'COMMISSION'  TO WS-DESC
               WHEN TX-WROFF
                   MOVE '5900000000' TO WS-DR-ACCT
                   MOVE '1100000000' TO WS-CR-ACCT
                   MOVE 'WRITE-OFF'   TO WS-DESC
               WHEN TX-REVERSE
      *            REVERSAL: SWAP DR/CR FROM THE ORIGINAL BILL ENTRY
                   MOVE '4100000000' TO WS-DR-ACCT
                   MOVE '1100000000' TO WS-CR-ACCT
                   MOVE 'REVERSAL'    TO WS-DESC
               WHEN OTHER
                   DISPLAY 'PRMGLPST5: UNKNOWN TXN ' TX-TYPE
                   EXIT PARAGRAPH
           END-EVALUATE

      *    FX-TRANSLATE THE AMOUNT TO REPORTING CURRENCY
           CALL 'FXTRIANG' USING TX-EFF-DT
                                 TX-CCY
                                 WS-RPT-CCY
                                 TX-AMT
                                 WS-AMT-RPT
                                 WS-RC

           ADD 1 TO WS-SEQ

           INITIALIZE GL-FEED-REC
           MOVE TX-COMPANY    TO GL-COMPANY-CD
           MOVE WS-BATCH-NO   TO GL-BATCH-NO
           MOVE WS-SEQ        TO GL-SEQ-NO
           MOVE TX-EFF-DT     TO GL-POST-DT GL-EFF-DT
           MOVE WS-DR-ACCT    TO GL-ACCT-NO
           MOVE TX-LOB        TO GL-LOB-CD
           MOVE TX-AMT        TO GL-DR-AMT
           MOVE ZERO          TO GL-CR-AMT
           MOVE TX-CCY        TO GL-CCY-CD
           MOVE WS-AMT-RPT    TO GL-DR-AMT-RPT
           MOVE ZERO          TO GL-CR-AMT-RPT
           MOVE 'PRMGLPST5'   TO GL-SOURCE-MOD
           MOVE TX-REF        TO GL-SOURCE-REF
           MOVE WS-DESC       TO GL-DESC
           WRITE GL-FEED-REC
           ADD TX-AMT TO WS-DR-TOTAL

           ADD 1 TO WS-SEQ
           MOVE WS-SEQ        TO GL-SEQ-NO
           MOVE WS-CR-ACCT    TO GL-ACCT-NO
           MOVE ZERO          TO GL-DR-AMT
           MOVE TX-AMT        TO GL-CR-AMT
           MOVE ZERO          TO GL-DR-AMT-RPT
           MOVE WS-AMT-RPT    TO GL-CR-AMT-RPT
           WRITE GL-FEED-REC
           ADD TX-AMT TO WS-CR-TOTAL
           .
