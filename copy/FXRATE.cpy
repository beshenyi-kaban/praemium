      ******************************************************************
      *  FXRATE  -  DAILY FX RATE TABLE  (BASE = USD)                  *
      *                                                                *
      *  RATE = UNITS OF CCY-CD PER 1 USD.   (E.G. EUR 0.92, GBP 0.78) *
      *  CROSS-RATES ARE TRIANGULATED THROUGH USD BY FXTRIANG.         *
      ******************************************************************
       01  FX-RATE-REC.
           05  FX-RATE-DT               PIC 9(08).
           05  FX-CCY-CD                PIC X(03).
           05  FX-MID-RATE              PIC S9(05)V9(09) COMP-3.
           05  FX-BID-RATE              PIC S9(05)V9(09) COMP-3.
           05  FX-ASK-RATE              PIC S9(05)V9(09) COMP-3.
           05  FX-SOURCE                PIC X(08).
           05  FILLER                   PIC X(16).
