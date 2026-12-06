       IDENTIFICATION DIVISION.
       PROGRAM-ID. QRCODE-TEST.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 QR-PTR          USAGE POINTER.
       01 QR-STRUCT       BASED.
          05 QR-VERSION   PIC S9(9) COMP-5.
          05 QR-WIDTH     PIC S9(9) COMP-5.
          05 QR-DATA-PTR  USAGE POINTER.
       01 WS-WIDTH-DISP   PIC Z(8)9.
       01 WS-TEXT          PIC X(20) VALUE "unsandbox-qr-ok"
                           & X"00".
       01 WS-ZERO         PIC S9(9) COMP-5 VALUE 0.
       01 WS-ONE          PIC S9(9) COMP-5 VALUE 1.
       01 WS-TWO          PIC S9(9) COMP-5 VALUE 2.

       PROCEDURE DIVISION.
       MAIN-LOGIC.
           CALL STATIC "QRcode_encodeString"
               USING BY REFERENCE WS-TEXT
                     BY VALUE WS-ZERO
                     BY VALUE WS-ONE
                     BY VALUE WS-TWO
                     BY VALUE WS-ONE
               RETURNING QR-PTR.

           IF QR-PTR NOT = NULL
               SET ADDRESS OF QR-STRUCT TO QR-PTR
               MOVE QR-WIDTH TO WS-WIDTH-DISP
               DISPLAY "QR:unsandbox-qr-ok:ROWS:"
                   FUNCTION TRIM(WS-WIDTH-DISP)
               CALL STATIC "QRcode_free" USING BY VALUE QR-PTR
           ELSE
               DISPLAY "QR encode failed"
           END-IF.

           STOP RUN.
