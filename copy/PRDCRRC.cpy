      ******************************************************************
      *  PRDCRRC  -  PRODUCER MASTER + COMMISSION RATE CARD            *
      *                                                                *
      *  PRODUCER (AGENT) MASTER, ONE ROW PER PRODUCER.  RATE CARD IS  *
      *  EFFECTIVE-DATED; PRMCOMM03 SELECTS THE ROW WHOSE EFF-DT <=    *
      *  POLICY-EFF-DT.  TIERS ARE EXPRESSED AS BASIS-POINTS (10000ths)*
      ******************************************************************
       01  PRD-MAST-REC.
           05  PRD-CD                   PIC X(08).
           05  PRD-NAME                 PIC X(40).
           05  PRD-TIN                  PIC X(09).
           05  PRD-TIN-TYPE             PIC X(01).
               88  PRD-EIN              VALUE 'E'.
               88  PRD-SSN              VALUE 'S'.
           05  PRD-1099-FLAG            PIC X(01).
               88  PRD-1099-OPT-IN      VALUE 'Y'.
               88  PRD-1099-OPT-OUT     VALUE 'N'.
           05  PRD-PAYEE-BANK.
               10  PRD-ROUTING          PIC X(09).
               10  PRD-ACCOUNT          PIC X(17).
               10  PRD-ACCT-TYPE        PIC X(01).
           05  PRD-ADDR.
               10  PRD-ADDR-LN1         PIC X(40).
               10  PRD-ADDR-LN2         PIC X(40).
               10  PRD-CITY             PIC X(25).
               10  PRD-STATE            PIC X(02).
               10  PRD-ZIP              PIC X(10).
           05  PRD-STATUS               PIC X(02).
           05  PRD-APPOINTED-DT         PIC 9(08).
           05  PRD-TERM-DT              PIC 9(08).
           05  FILLER                   PIC X(16).

       01  PRD-RATE-REC.
           05  PRD-RATE-KEY.
               10  PRD-R-CD             PIC X(08).
               10  PRD-R-LOB            PIC X(04).
               10  PRD-R-STATE          PIC X(02).
               10  PRD-R-EFF-DT         PIC 9(08).
           05  PRD-R-NEW-PCT-BPS        PIC 9(05).
           05  PRD-R-RNW-PCT-BPS        PIC 9(05).
           05  PRD-R-OVRD-PCT-BPS       PIC 9(05).
      *    TIERED CONTINGENT (PROFIT-SHARING) - APPLIED TO TOTAL
      *    EARNED PREMIUM AT YEAR-END BY PRMCOMM03.  RATES SHOWN BELOW
      *    ARE *MARGINAL* TIER RATES (E.G. 5% ON 0-100K, 7% ON 100K-250K)
           05  PRD-R-TIER-CT            PIC 9(02).
           05  PRD-R-TIER OCCURS 8 TIMES.
               10  PRD-R-T-LOWER        PIC S9(11)V99 COMP-3.
               10  PRD-R-T-UPPER        PIC S9(11)V99 COMP-3.
               10  PRD-R-T-PCT-BPS      PIC 9(05).
           05  PRD-R-LR-FLOOR-BPS       PIC 9(05).
           05  PRD-R-LR-CEILING-BPS     PIC 9(05).
           05  FILLER                   PIC X(08).
