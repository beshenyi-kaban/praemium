       IDENTIFICATION DIVISION.
       PROGRAM-ID. PRMPOST02.
      ******************************************************************
      *  PRMPOST02  -  CASH RECEIPT POSTING                            *
      *                                                                *
      *  CONSUMES THE DAILY LOCKBOX / ACH / AGENCY-SWEEP CASH FILE     *
      *  (PMT-IN) AND APPLIES EACH RECEIPT AGAINST OPEN INSTALLMENTS   *
      *  FOR THE TARGET POLICY USING THE CONFIGURED WATERFALL:         *
      *                                                                *
      *      OLDEST DUE DATE FIRST                                     *
      *      WITHIN A DUE DATE: PREMIUM, THEN FEE, THEN TAX            *
      *                                                                *
      *  SHORT-PAYMENTS AND OVER-PAYMENTS ARE WRITTEN TO THE SUSPENSE  *
      *  FILE FOR MANUAL DISPOSITION.                                  *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PMT-IN  ASSIGN TO PMTIN
                  ORGANIZATION IS SEQUENTIAL.
           SELECT BILL-DA ASSIGN TO BILLDA
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS DYNAMIC
                  RECORD KEY   IS BILL-KEY
                  STATUS       IS WS-FS.
           SELECT SUSP-OUT ASSIGN TO SUSPOUT
                  ORGANIZATION IS SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  PMT-IN.
       01  PMT-REC.
           05  PMT-COMPANY              PIC X(03).
           05  PMT-POLICY-NO            PIC X(15).
           05  PMT-RCVD-DT              PIC 9(08).
           05  PMT-CCY                  PIC X(03).
           05  PMT-AMT                  PIC S9(11)V99 COMP-3.
           05  PMT-CHANNEL              PIC X(01).
               88  PMT-LOCKBOX          VALUE 'L'.
               88  PMT-ACH              VALUE 'A'.
               88  PMT-SWEEP            VALUE 'S'.
           05  PMT-REF                  PIC X(20).
           05  FILLER                   PIC X(20).

       FD  BILL-DA.
           COPY BILLREC.
       FD  SUSP-OUT.
       01  SUSP-REC                     PIC X(120).

       WORKING-STORAGE SECTION.
       01  WS-FS                        PIC X(02).
       01  WS-EOF                       PIC X VALUE 'N'.
           88  END-OF-FILE              VALUE 'Y'.
       01  WS-REMAIN                    PIC S9(11)V99 COMP-3.
       01  WS-APPLY                    PIC S9(11)V99 COMP-3.
       01  WS-SUSP-LINE                 PIC X(120).
       01  WS-CNT-APPLIED               PIC 9(09) COMP VALUE ZERO.
       01  WS-CNT-SUSP                  PIC 9(09) COMP VALUE ZERO.

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN INPUT  PMT-IN
                I-O    BILL-DA
                OUTPUT SUSP-OUT
           PERFORM 1000-READ-PMT
           PERFORM UNTIL END-OF-FILE
               MOVE PMT-AMT TO WS-REMAIN
               PERFORM 2000-APPLY-WATERFALL
               IF WS-REMAIN > 0
                   PERFORM 3000-WRITE-SUSPENSE
               END-IF
               PERFORM 1000-READ-PMT
           END-PERFORM
           CLOSE PMT-IN BILL-DA SUSP-OUT
           DISPLAY 'PRMPOST02 APPLIED:  ' WS-CNT-APPLIED
           DISPLAY 'PRMPOST02 SUSPENSE: ' WS-CNT-SUSP
           GOBACK.

       1000-READ-PMT.
           READ PMT-IN
               AT END SET END-OF-FILE TO TRUE
           END-READ.

      ******************************************************************
      *  2000-APPLY-WATERFALL                                          *
      *  POSITION CURSOR ON FIRST OPEN BILL FOR THE POLICY, THEN       *
      *  WALK FORWARD UNTIL EITHER (A) WS-REMAIN GOES TO ZERO, OR      *
      *  (B) NO MORE OPEN BILLS EXIST.                                 *
      ******************************************************************
       2000-APPLY-WATERFALL.
           MOVE PMT-COMPANY  TO BILL-COMPANY-CD
           MOVE PMT-POLICY-NO TO BILL-POLICY-NO
           MOVE 0  TO BILL-MOD-SEQ
           MOVE 0  TO BILL-INST-NO
           START BILL-DA KEY >= BILL-KEY
           IF WS-FS NOT = '00'
               EXIT PARAGRAPH
           END-IF

           PERFORM UNTIL WS-REMAIN <= 0 OR WS-FS NOT = '00'
               READ BILL-DA NEXT
               IF WS-FS = '00'
                   IF BILL-COMPANY-CD = PMT-COMPANY
                      AND BILL-POLICY-NO = PMT-POLICY-NO
                      AND BILL-OPEN
                       COMPUTE WS-APPLY =
                           FUNCTION MIN(WS-REMAIN
                                  (BILL-TOTAL-AMT - BILL-PAID-AMT))
                       ADD WS-APPLY TO BILL-PAID-AMT
                       SUBTRACT WS-APPLY FROM WS-REMAIN
                       IF BILL-PAID-AMT >= BILL-TOTAL-AMT
                           MOVE 'PD' TO BILL-STATUS
                       ELSE
                           MOVE 'PT' TO BILL-STATUS
                       END-IF
                       REWRITE BILL-REC
                       ADD 1 TO WS-CNT-APPLIED
                   END-IF
               END-IF
           END-PERFORM
           .

       3000-WRITE-SUSPENSE.
           STRING PMT-COMPANY DELIMITED BY SIZE
                  PMT-POLICY-NO DELIMITED BY SIZE
                  PMT-REF DELIMITED BY SIZE
                  WS-REMAIN DELIMITED BY SIZE
                  INTO WS-SUSP-LINE
           MOVE WS-SUSP-LINE TO SUSP-REC
           WRITE SUSP-REC
           ADD 1 TO WS-CNT-SUSP
           .
