      ******************************************************************
      *  PRMMAST  -  PREMIUM MASTER RECORD (POLICY MOD LEVEL)          *
      *                                                                *
      *  ONE ROW PER (POLICY-NO, MOD-SEQ).  MOD-SEQ = 0 FOR ORIGINAL   *
      *  ISSUE; INCREMENTED ON EACH ENDORSEMENT OR RENEWAL.            *
      *                                                                *
      *  ALL MONETARY FIELDS ARE PIC S9(11)V99 COMP-3 (HALFWORD-       *
      *  ALIGNED).  TOLERANCES UP TO 999,999,999,999.99 -- ADEQUATE    *
      *  FOR LARGE COMMERCIAL UMBRELLA RISKS.                          *
      ******************************************************************
       01  PRM-MAST-REC.
           05  PRM-KEY.
               10  PRM-COMPANY-CD       PIC X(03).
               10  PRM-POLICY-NO        PIC X(15).
               10  PRM-MOD-SEQ          PIC 9(03).
           05  PRM-LOB-CD               PIC X(04).
           05  PRM-STATE-CD             PIC X(02).
           05  PRM-PRODUCER-CD          PIC X(08).
           05  PRM-SUB-PRODUCER-CD      PIC X(08).
      *    EFFECTIVE / EXPIRATION ARE *INCLUSIVE* (12:01 AM TO 12:01 AM)
           05  PRM-EFF-DT               PIC 9(08).
           05  PRM-EXP-DT               PIC 9(08).
           05  PRM-CANCEL-DT            PIC 9(08).
           05  PRM-REINST-DT            PIC 9(08).
           05  PRM-BILL-METHOD          PIC X(01).
               88  PRM-DIRECT-BILL      VALUE 'D'.
               88  PRM-AGENCY-BILL      VALUE 'A'.
               88  PRM-LIST-BILL        VALUE 'L'.
               88  PRM-PAYROLL-DED      VALUE 'P'.
           05  PRM-BILL-FREQ            PIC X(01).
               88  PRM-FREQ-ANNUAL      VALUE 'A'.
               88  PRM-FREQ-SEMI        VALUE 'S'.
               88  PRM-FREQ-QUARTER     VALUE 'Q'.
               88  PRM-FREQ-MONTHLY     VALUE 'M'.
           05  PRM-CCY-CD               PIC X(03).
           05  PRM-WRITTEN-PREM         PIC S9(11)V99 COMP-3.
           05  PRM-EARNED-PREM          PIC S9(11)V99 COMP-3.
           05  PRM-UNEARN-PREM          PIC S9(11)V99 COMP-3.
           05  PRM-FEE-AMT              PIC S9(09)V99 COMP-3.
           05  PRM-TAX-AMT              PIC S9(09)V99 COMP-3.
      *    SHORT-RATE FACTOR APPLIES ON INSURED-REQUESTED CANCEL ONLY
           05  PRM-SHORT-RATE-PCT       PIC S9(03)V9(04) COMP-3.
           05  PRM-STATUS-CD            PIC X(02).
               88  PRM-STAT-ACTIVE      VALUE 'AC'.
               88  PRM-STAT-CANCELLED   VALUE 'CN'.
               88  PRM-STAT-EXPIRED     VALUE 'EX'.
               88  PRM-STAT-PENDING     VALUE 'PD'.
           05  PRM-AUDIT-TS             PIC X(26).
           05  PRM-AUDIT-USER           PIC X(08).
           05  FILLER                   PIC X(16).
