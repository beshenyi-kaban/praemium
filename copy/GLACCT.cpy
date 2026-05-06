      ******************************************************************
      *  GLACCT  -  GENERAL LEDGER FEED RECORD (FBA)                   *
      *                                                                *
      *  PAIRED DEBIT/CREDIT POSTINGS. SUM OF DR-AMT MINUS SUM OF      *
      *  CR-AMT WITHIN A POST-BATCH MUST EQUAL ZERO.                   *
      ******************************************************************
       01  GL-FEED-REC.
           05  GL-COMPANY-CD            PIC X(03).
           05  GL-BATCH-NO              PIC X(10).
           05  GL-SEQ-NO                PIC 9(07).
           05  GL-POST-DT               PIC 9(08).
           05  GL-EFF-DT                PIC 9(08).
           05  GL-ACCT-NO               PIC X(10).
           05  GL-COST-CTR              PIC X(06).
           05  GL-LOB-CD                PIC X(04).
           05  GL-DR-AMT                PIC S9(13)V99 COMP-3.
           05  GL-CR-AMT                PIC S9(13)V99 COMP-3.
           05  GL-CCY-CD                PIC X(03).
           05  GL-FX-RATE               PIC S9(05)V9(09) COMP-3.
           05  GL-DR-AMT-RPT            PIC S9(13)V99 COMP-3.
           05  GL-CR-AMT-RPT            PIC S9(13)V99 COMP-3.
           05  GL-SOURCE-MOD            PIC X(08).
           05  GL-SOURCE-REF            PIC X(20).
           05  GL-DESC                  PIC X(40).
           05  FILLER                   PIC X(16).
