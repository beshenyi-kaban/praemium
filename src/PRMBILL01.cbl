       IDENTIFICATION DIVISION.
       PROGRAM-ID. PRMBILL01.
      ******************************************************************
      *  PRMBILL01  -  PREMIUM INSTALLMENT GENERATION                  *
      *                                                                *
      *  READS THE PREMIUM-MASTER (PRM-MAST) EVENT FEED FROM THE       *
      *  POLICY ADMIN SYSTEM AND PRODUCES A BILLING SCHEDULE FOR EACH  *
      *  POLICY MOD ACCORDING TO THE BILL FREQUENCY:                   *
      *                                                                *
      *      A   -> 1   INSTALLMENT  (ANNUAL)                          *
      *      S   -> 2   INSTALLMENTS (SEMI-ANNUAL)                     *
      *      Q   -> 4   INSTALLMENTS (QUARTERLY)                       *
      *      M   -> 12  INSTALLMENTS (MONTHLY)                         *
      *                                                                *
      *  AMOUNTS ARE EQUALLY DIVIDED, WITH ANY ROUNDING REMAINDER      *
      *  BOOKED ONTO THE FIRST INSTALLMENT.  DUE-DATE IS COMPUTED      *
      *  BY ADDING 30 / 60 / 90 / 180 DAYS TO PRM-EFF-DT FOR THE       *
      *  FIRST INSTALLMENT, THEN ADVANCING ONE PERIOD PER INSTALLMENT. *
      *                                                                *
      *  AGENCY-BILL POLICIES ARE BILLED AS A SINGLE INSTALLMENT WITH  *
      *  DUE DATE = EFFECTIVE DATE + 45 DAYS, IN ACCORDANCE WITH THE   *
      *  STANDARD AGENCY ACCOUNT-CURRENT TERMS.                        *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PRM-IN  ASSIGN TO PRMIN
                  ORGANIZATION IS SEQUENTIAL.
           SELECT BILL-OUT ASSIGN TO BILLOUT
                  ORGANIZATION IS SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  PRM-IN.
           COPY PRMMAST.
       FD  BILL-OUT.
           COPY BILLREC.

       WORKING-STORAGE SECTION.
       01  WS-EOF                       PIC X VALUE 'N'.
           88  END-OF-FILE              VALUE 'Y'.

       01  WS-NUM-INST                  PIC 9(03).
       01  WS-INST-IX                   PIC 9(03).
       01  WS-PERIOD-DAYS               PIC S9(09) COMP.
       01  WS-FIRST-DUE-DAYS            PIC S9(09) COMP VALUE 30.
       01  WS-DUE-DT                    PIC 9(08).
       01  WS-INV-NO                    PIC 9(12).
       01  WS-PER-INST-AMT              PIC S9(11)V99 COMP-3.
       01  WS-REMAINDER                 PIC S9(11)V99 COMP-3.
       01  WS-TOTAL                     PIC S9(11)V99 COMP-3.
       01  WS-COUNT-OUT                 PIC 9(09) COMP VALUE ZERO.

       01  WS-MULTIPLIER                PIC S9(09) COMP.

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN INPUT PRM-IN
                OUTPUT BILL-OUT
           PERFORM 1000-READ
           PERFORM UNTIL END-OF-FILE
               PERFORM 2000-PROCESS-POLICY
               PERFORM 1000-READ
           END-PERFORM
           CLOSE PRM-IN BILL-OUT
           DISPLAY 'PRMBILL01: ' WS-COUNT-OUT ' INSTALLMENTS WRITTEN'
           GOBACK.

       1000-READ.
           READ PRM-IN
               AT END SET END-OF-FILE TO TRUE
           END-READ.

       2000-PROCESS-POLICY.
      *    DERIVE NUMBER OF INSTALLMENTS FROM BILL FREQUENCY.
           EVALUATE PRM-BILL-FREQ
               WHEN 'A' MOVE 1 TO WS-NUM-INST
                        MOVE 365 TO WS-PERIOD-DAYS
               WHEN 'S' MOVE 2 TO WS-NUM-INST
                        MOVE 180 TO WS-PERIOD-DAYS
               WHEN 'Q' MOVE 4 TO WS-NUM-INST
                        MOVE 90  TO WS-PERIOD-DAYS
               WHEN 'M' MOVE 12 TO WS-NUM-INST
                        MOVE 30  TO WS-PERIOD-DAYS
               WHEN OTHER
                        DISPLAY 'PRMBILL01: BAD FREQ ' PRM-BILL-FREQ
                        EXIT PARAGRAPH
           END-EVALUATE

      *    AGENCY BILL: ALWAYS A SINGLE 45-DAY INSTALLMENT
           IF PRM-AGENCY-BILL
               MOVE 1 TO WS-NUM-INST
               MOVE 45 TO WS-FIRST-DUE-DAYS
           END-IF

      *    GROSS AMOUNT
           COMPUTE WS-TOTAL =
                   PRM-WRITTEN-PREM + PRM-FEE-AMT + PRM-TAX-AMT

      *    EQUAL DIVIDE - REMAINDER ON FIRST INSTALLMENT
           COMPUTE WS-PER-INST-AMT ROUNDED = WS-TOTAL / WS-NUM-INST
           COMPUTE WS-REMAINDER =
                   WS-TOTAL - (WS-PER-INST-AMT * WS-NUM-INST)

           PERFORM VARYING WS-INST-IX FROM 1 BY 1
                   UNTIL WS-INST-IX > WS-NUM-INST
               INITIALIZE BILL-REC
               MOVE PRM-COMPANY-CD       TO BILL-COMPANY-CD
               MOVE PRM-POLICY-NO        TO BILL-POLICY-NO
               MOVE PRM-MOD-SEQ          TO BILL-MOD-SEQ
               MOVE WS-INST-IX           TO BILL-INST-NO
               MOVE PRM-CCY-CD           TO BILL-CCY-CD

               COMPUTE WS-MULTIPLIER =
                       WS-FIRST-DUE-DAYS
                       + WS-PERIOD-DAYS * (WS-INST-IX - 1)
               CALL 'DT-ADD-DAYS' USING PRM-EFF-DT
                                        WS-MULTIPLIER
                                        WS-DUE-DT
               MOVE WS-DUE-DT            TO BILL-DUE-DT
               MOVE PRM-EFF-DT           TO BILL-INVOICE-DT

               COMPUTE WS-INV-NO =
                       FUNCTION NUMVAL(PRM-POLICY-NO(11:5))
                       * 1000 + WS-INST-IX
               MOVE WS-INV-NO            TO BILL-INVOICE-NO

               MOVE WS-PER-INST-AMT      TO BILL-TOTAL-AMT
               IF WS-INST-IX = 1
                   ADD WS-REMAINDER      TO BILL-TOTAL-AMT
               END-IF

      *        ALLOCATE PREMIUM / FEE / TAX PROPORTIONALLY.
      *        TAX AND FEE ARE BILLED ON THE FIRST INSTALLMENT IN FULL
      *        TO MEET STATE PREMIUM-TAX REMITTANCE TIMING.
               IF WS-INST-IX = 1
                   MOVE PRM-FEE-AMT      TO BILL-FEE-AMT
                   MOVE PRM-TAX-AMT      TO BILL-TAX-AMT
                   COMPUTE BILL-PREMIUM-AMT =
                           BILL-TOTAL-AMT
                           - PRM-FEE-AMT - PRM-TAX-AMT
               ELSE
                   MOVE ZERO             TO BILL-FEE-AMT
                   MOVE ZERO             TO BILL-TAX-AMT
                   MOVE BILL-TOTAL-AMT   TO BILL-PREMIUM-AMT
               END-IF

               MOVE 'OP'                 TO BILL-STATUS
               MOVE ZERO                 TO BILL-PAID-AMT
                                            BILL-WRITE-OFF-AMT
                                            BILL-COMM-AMT
                                            BILL-DUNN-LEVEL

               WRITE BILL-REC
               ADD 1 TO WS-COUNT-OUT
           END-PERFORM
           .
