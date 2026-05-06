       IDENTIFICATION DIVISION.
       PROGRAM-ID. PRMSWEEP4.
      ******************************************************************
      *  PRMSWEEP4  -  AGENCY-BILL SWEEP / ACCOUNT-CURRENT             *
      *                                                                *
      *  ON THE AGENT-CURRENT CYCLE (TYPICALLY 45 DAYS AFTER POLICY    *
      *  EFFECTIVE) THE AGENT REMITS TO THE CARRIER THE *NET* OF       *
      *  PREMIUM COLLECTED LESS COMMISSION EARNED.                     *
      *                                                                *
      *      AGENT-NET-DUE = SUM(BILL-TOTAL-AMT)                       *
      *                    - SUM(COMMISSION-EARNED-ON-THESE-BILLS)     *
      *                                                                *
      *  THIS PROGRAM:                                                 *
      *    1) SELECTS OPEN AGENCY-BILL INSTALLMENTS WHOSE DUE-DATE     *
      *       FALLS IN THE SWEEP WINDOW.                               *
      *    2) COMPUTES THE COMMISSION OFFSET USING THE PRODUCER RATE   *
      *       CARD (NEW VS RENEWAL FOR THE PARENT POLICY).             *
      *    3) WRITES THE SWEEP REGISTER (ONE LINE PER PRODUCER) AND    *
      *       MARKS THE INSTALLMENTS AS 'PD' (PAID).                   *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT BILL-DA  ASSIGN TO BILLDA
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS DYNAMIC
                  RECORD KEY   IS BILL-KEY
                  STATUS       IS WS-FS.
           SELECT PRM-DA   ASSIGN TO PRMDA
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS RANDOM
                  RECORD KEY   IS PRM-KEY
                  STATUS       IS WS-PFS.
           SELECT REG-OUT  ASSIGN TO REGOUT
                  ORGANIZATION IS SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  BILL-DA.
           COPY BILLREC.
       FD  PRM-DA.
           COPY PRMMAST.
       FD  REG-OUT.
       01  REG-REC                      PIC X(132).

       WORKING-STORAGE SECTION.
       01  WS-FS                        PIC X(02).
       01  WS-PFS                       PIC X(02).

       01  WS-WINDOW-START              PIC 9(08).
       01  WS-WINDOW-END                PIC 9(08).
       01  WS-CURR-PRD                  PIC X(08).
       01  WS-SUM-PREM                  PIC S9(13)V99 COMP-3.
       01  WS-SUM-COMM                  PIC S9(13)V99 COMP-3.
       01  WS-SUM-NET                   PIC S9(13)V99 COMP-3.
       01  WS-COMM-PCT                  PIC S9(05)V9(04) COMP-3.
       01  WS-COMM-AMT                  PIC S9(11)V99 COMP-3.

       LINKAGE SECTION.
       01  L-PARM.
           05  L-PARM-LEN               PIC S9(04) COMP.
           05  L-PARM-DATA.
               10  L-WS                 PIC 9(08).
               10  L-WE                 PIC 9(08).

       PROCEDURE DIVISION USING L-PARM.
       0000-MAIN.
           MOVE L-WS TO WS-WINDOW-START
           MOVE L-WE TO WS-WINDOW-END

           OPEN I-O    BILL-DA
                INPUT  PRM-DA
                OUTPUT REG-OUT

           MOVE SPACES TO WS-CURR-PRD
           MOVE ZERO   TO WS-SUM-PREM WS-SUM-COMM

           MOVE LOW-VALUES TO BILL-KEY
           START BILL-DA KEY >= BILL-KEY
           IF WS-FS NOT = '00'
               GO TO SWEEP-EXIT
           END-IF

           PERFORM UNTIL WS-FS NOT = '00'
               READ BILL-DA NEXT
               IF WS-FS = '00' AND BILL-OPEN
                   IF BILL-DUE-DT >= WS-WINDOW-START
                      AND BILL-DUE-DT <= WS-WINDOW-END
                       PERFORM 2000-SWEEP-ONE
                   END-IF
               END-IF
           END-PERFORM

           IF WS-CURR-PRD NOT = SPACES
               PERFORM 3000-FLUSH-PRD
           END-IF

       SWEEP-EXIT.
           CLOSE BILL-DA PRM-DA REG-OUT
           GOBACK.

      ******************************************************************
      *  2000-SWEEP-ONE                                                *
      *  LOOK UP PARENT POLICY TO DETERMINE PRODUCER + RENEWAL FLAG.   *
      *  ASSUME RATE CARD ALREADY APPLIED COMMISSION INTO BILL-COMM.   *
      ******************************************************************
       2000-SWEEP-ONE.
           MOVE BILL-COMPANY-CD TO PRM-COMPANY-CD
           MOVE BILL-POLICY-NO  TO PRM-POLICY-NO
           MOVE BILL-MOD-SEQ    TO PRM-MOD-SEQ
           READ PRM-DA
           IF WS-PFS NOT = '00'
               EXIT PARAGRAPH
           END-IF
           IF NOT PRM-AGENCY-BILL
               EXIT PARAGRAPH
           END-IF

           IF PRM-PRODUCER-CD NOT = WS-CURR-PRD
              AND WS-CURR-PRD NOT = SPACES
               PERFORM 3000-FLUSH-PRD
           END-IF
           MOVE PRM-PRODUCER-CD TO WS-CURR-PRD

           ADD BILL-TOTAL-AMT TO WS-SUM-PREM
           ADD BILL-COMM-AMT  TO WS-SUM-COMM

           MOVE 'PD' TO BILL-STATUS
           MOVE BILL-TOTAL-AMT TO BILL-PAID-AMT
           REWRITE BILL-REC
           .

       3000-FLUSH-PRD.
           COMPUTE WS-SUM-NET = WS-SUM-PREM - WS-SUM-COMM
           STRING 'SWEEP ' WS-CURR-PRD ' GROSS=' WS-SUM-PREM
                  ' COMM=' WS-SUM-COMM ' NET='  WS-SUM-NET
                  DELIMITED BY SIZE INTO REG-REC
           WRITE REG-REC
           MOVE ZERO TO WS-SUM-PREM WS-SUM-COMM
           .
