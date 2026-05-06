      ******************************************************************
      *  BILLREC  -  PREMIUM BILLING SCHEDULE / INSTALLMENT             *
      *                                                                 *
      *  ONE ROW PER (POLICY-NO, MOD-SEQ, INSTALLMENT-NO).  GENERATED   *
      *  BY PRMBILL01 ON ISSUE / RENEWAL / ENDORSEMENT.  PAID-AMT IS    *
      *  UPDATED IN PLACE BY PRMPOST02.                                 *
      ******************************************************************
       01  BILL-REC.
           05  BILL-KEY.
               10  BILL-COMPANY-CD      PIC X(03).
               10  BILL-POLICY-NO       PIC X(15).
               10  BILL-MOD-SEQ         PIC 9(03).
               10  BILL-INST-NO         PIC 9(03).
           05  BILL-DUE-DT              PIC 9(08).
           05  BILL-INVOICE-DT          PIC 9(08).
           05  BILL-INVOICE-NO          PIC X(12).
           05  BILL-CCY-CD              PIC X(03).
           05  BILL-PREMIUM-AMT         PIC S9(11)V99 COMP-3.
           05  BILL-FEE-AMT             PIC S9(09)V99 COMP-3.
           05  BILL-TAX-AMT             PIC S9(09)V99 COMP-3.
           05  BILL-TOTAL-AMT           PIC S9(11)V99 COMP-3.
           05  BILL-PAID-AMT            PIC S9(11)V99 COMP-3.
           05  BILL-WRITE-OFF-AMT       PIC S9(09)V99 COMP-3.
           05  BILL-COMM-AMT            PIC S9(09)V99 COMP-3.
           05  BILL-STATUS              PIC X(02).
               88  BILL-OPEN            VALUE 'OP'.
               88  BILL-PAID            VALUE 'PD'.
               88  BILL-PARTIAL         VALUE 'PT'.
               88  BILL-VOID            VALUE 'VD'.
               88  BILL-WRITTEN-OFF     VALUE 'WO'.
           05  BILL-DUNN-LEVEL          PIC 9(01).
           05  BILL-LAST-DUNN-DT        PIC 9(08).
           05  FILLER                   PIC X(16).
