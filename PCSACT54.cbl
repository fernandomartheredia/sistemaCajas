       IDENTIFICATION DIVISION.                                         00010030
       PROGRAM-ID. PCSACT54.                                            00020068
      ******************************************************************00021074
      * SISTEMA..: CAJAS DE SEGURIAD                                   *00022074
      * TRANSACC.: S354                                                *00023074
      * VERSION..: 01                                         FEB 2025 *00024074
      * ANALISTAS: MARIO DEANDREIS / JUAN ALMEIDA.                     *00025074
      *                                                                *00026074
      *                                                                *00027074
      * OBJETIVO.: MENU LISTADO DE CAJAS DE SEGURIDAD.                 *00028074
      *                                                                *00029074
      ******************************************************************00029174
       DATA DIVISION.                                                   00030030
       FILE SECTION.                                                    00040030
                                                                        00040177
      ******************************************************************00041077
       WORKING-STORAGE SECTION.                                         00050030
      ******************************************************************00051077
                                                                        00060030
       01 WS-VARIABLES.                                                 00280030
          05 WS-MAP         PIC X(07)       VALUE 'MCACT54'.            00290077
          05 WS-MAPSET      PIC X(07)       VALUE 'MCACT54'.            00320077
          05 WS-LONG        PIC S9(04) COMP.                            00330077
          05 WS-RESP        PIC S9(04) COMP.                            00340077
          05 SW-CONFIRMAR   PIC X           VALUE 'Y'.                  00350077
          05 WS-NORMAL      PIC X           VALUE '*'.                  00360077
          05 WS-ENTER       PIC X           VALUE ' '.                  00370077
          03 WS-ABSTIME     PIC S9(16) COMP VALUE +0.                   00371077
          03 WS-FECHA       PIC X(10)       VALUE SPACES.               00372077
          03 WS-SEP-DATE    PIC X           VALUE '/'.                  00373077
          03 WS-MAP-MSG     PIC X(72).                                  00373177
                                                                        00380030
       01 FILLER       PIC X(30)  VALUE '*-> COMMAREA     '.            00380161
       01 WS-COMMAREA.                                                  00380261
          03 WS-CM-ESTADO            PIC X(01) VALUE SPACES.            00380361
          03 WS-CM-TIPO              PIC X(03) VALUE SPACES.            00380461
          03 WS-CM-STATUS            PIC 9(01) VALUE ZEROS.             00380561
          03 WS-CM-CAJAS             PIC 9(02) VALUE ZEROS.             00380661
          03 WS-CM-I                 PIC 9(02) VALUE ZEROS.             00380761
          03 WS-CM-TABLA.                                               00380861
             05 WS-CM-NUMEROS  OCCURS 20 TIMES.                         00380961
                10 WS-CM-NROCAJA        PIC 9(03) VALUE ZEROS.          00381061
          03 WS-CM-PRIMER            PIC 9(03) VALUE ZEROS.             00381161
          03 WS-CM-ULTIMO            PIC 9(03) VALUE ZEROS.             00381261
          03 WS-CM-CONFIRMAR         PIC X(01) VALUE SPACES.            00381361
          03 WS-CM-TIPO2             PIC X(03) VALUE SPACES.            00381461
          03 FILLER                  PIC X(44).                         00381561
                                                                        00381661
                                                                        00390030
       01 FILLER       PIC X(20)  VALUE '*-> COPY DEL MAPA'.            00400030
       COPY MCACT54.                                                    00410068
                                                                        00420030
       01 FILLER       PIC X(20)  VALUE '*-> COPY DFHBMSCA'.            00430030
       COPY DFHBMSCA.                                                   00440030
                                                                        00450030
       01 FILLER       PIC X(20)  VALUE '*-> COPY DE DFHAID'.           00460030
       COPY DFHAID.                                                     00470030
                                                                        00520030
       LINKAGE SECTION.                                                 00530030
                                                                        00540030
         01 DFHCOMMAREA PIC X(500).                                     00550061
                                                                        00560030
      *---------------------------------------------------------------- 00561074
      *                                                                 00562074
      *---------------------------------------------------------------- 00563074
       PROCEDURE DIVISION.                                              00570030
                                                                        00580030
       MAIN-PROGRAM.                                                    00590030
                                                                        00590174
           MOVE DFHCOMMAREA TO WS-COMMAREA.                             00591074
                                                                        00600030
           IF EIBCALEN = 0                                              00601074
              PERFORM 1000I-INICIALIZAR-MAP                             00602074
                 THRU 1000F-INICIALIZAR-MAP                             00603074
           END-IF.                                                      00604074
                                                                        00605074
           PERFORM 1100I-RECEIVE-MAP                                    00606074
              THRU 1100F-RECEIVE-MAP.                                   00607074
                                                                        00608074
           PERFORM 1200I-EVAL-TECLA-PULSADA                             00609074
              THRU 1200F-EVAL-TECLA-PULSADA.                            00609174
                                                                        00609274
       MAIN-PROGRAM-FINAL. EXIT.                                        00660174
                                                                        00660274
      *---------------------------------------------------------------- 00660374
      * INICIALIZAR EL MAPA DE LA PANTALLA.                             00660474
      *---------------------------------------------------------------- 00660574
       1000I-INICIALIZAR-MAP.                                           00660674
                                                                        00660774
           MOVE LENGTH OF MCACT54O TO WS-LONG                           00660874
           MOVE LOW-VALUES TO MCACT54O                                  00660974
           MOVE 'SELECCIONAR OPCIÓN' TO MSSGO                           00661077
                                                                        00661277
           PERFORM 1400I-DATE-TIME                                      00662274
              THRU 1400F-DATE-TIME                                      00662374
                                                                        00662474
           PERFORM 1300I-SEND-MAP                                       00662574
              THRU 1300F-SEND-MAP                                       00662674
                                                                        00662774
           IF WS-RESP = DFHRESP(NORMAL)                                 00662874
              PERFORM 9000I-RETURN-TRANSID                              00662974
                 THRU 9000F-RETURN-TRANSID                              00663074
           ELSE                                                         00663174
              MOVE 'TRANS. S354 FINALIZADA C/ERROR' TO WS-MAP-MSG       00663277
              PERFORM 9500I-VISUALIZAR-MENSAJE                          00663374
                 THRU 9500F-VISUALIZAR-MENSAJE                          00663474
           END-IF.                                                      00663574
                                                                        00663674
       1000F-INICIALIZAR-MAP. EXIT.                                     00663774
                                                                        00663874
      *---------------------------------------------------------------- 00841374
      * RECIBIR EL MAPA DESDE LA PANTALLA.                              00841475
      *---------------------------------------------------------------- 00841574
       1100I-RECEIVE-MAP.                                               00841674
                                                                        00841774
           MOVE LENGTH OF MCACT54O TO WS-LONG.                          00841874
                                                                        00841974
           EXEC CICS                                                    00842074
              RECEIVE MAP (WS-MAP)                                      00842174
              MAPSET (WS-MAPSET)                                        00842274
              INTO   (MCACT54I)                                         00842374
              RESP   (WS-RESP)                                          00842474
           END-EXEC.                                                    00842574
                                                                        00842674
       1100F-RECEIVE-MAP. EXIT.                                         00842774
                                                                        00842874
      *---------------------------------------------------------------- 00842974
      * EVALUAR LA TECLA PULSADA POR EL OPERADOR.                       00843074
      *---------------------------------------------------------------- 00843174
       1200I-EVAL-TECLA-PULSADA.                                        00843274
                                                                        00843374
           EVALUATE EIBAID                                              00843474
                                                                        00843574
               WHEN DFHPF1                                              00843674
                    PERFORM 2000I-LIS-CAJ-SAG-LIB                       00843774
                       THRU 2000F-LIS-CAJ-SAG-LIB                       00843874
                                                                        00843974
               WHEN DFHPF3                                              00844074
                    PERFORM 2100I-LIS-CAJ-SAG-OCU                       00844274
                       THRU 2100F-LIS-CAJ-SAG-OCU                       00844374
                                                                        00844474
               WHEN DFHPF12                                             00844574
                    PERFORM 9999I-VOLVER                                00844674
                       THRU 9999F-VOLVER                                00844774
                                                                        00844974
               WHEN OTHER                                               00845074
                    MOVE LOW-VALUES TO MCACT54O                         00845174
                    MOVE 'TECLA PRESIONADA INVALIDA' TO MSSGO           00845277
                                                                        00845474
                    PERFORM 1400I-DATE-TIME                             00845574
                       THRU 1400F-DATE-TIME                             00845674
                                                                        00845774
                    PERFORM 1300I-SEND-MAP                              00845874
                       THRU 1300F-SEND-MAP                              00845974
                                                                        00846074
                    PERFORM 9000I-RETURN-TRANSID                        00846174
                       THRU 9000F-RETURN-TRANSID                        00846274
                                                                        00846374
           END-EVALUATE.                                                00846474
                                                                        00846574
       1200F-EVAL-TECLA-PULSADA. EXIT.                                  00846674
                                                                        00846774
      *---------------------------------------------------------------- 00846874
      * ENVIAR EL MAPA A LA PANTALLA.                                   00846974
      *---------------------------------------------------------------- 00847074
       1300I-SEND-MAP.                                                  00847174
                                                                        00847274
           EXEC CICS                                                    00847374
              SEND MAP (WS-MAP)                                         00847474
              MAPSET (WS-MAPSET)                                        00847574
              FROM (MCACT54O)                                           00847674
              LENGTH (WS-LONG)                                          00847774
              ERASE                                                     00847874
              FREEKB                                                    00847974
              RESP   (WS-RESP)                                          00848074
           END-EXEC.                                                    00848174
                                                                        00848274
       1300F-SEND-MAP. EXIT.                                            00848374
                                                                        00848430
      *---------------------------------------------------------------- 00848574
      * RECUPERAR FECHA Y HORA DEL SISTEMA.                             00848674
      *---------------------------------------------------------------- 00848774
       1400I-DATE-TIME.                                                 00848874
                                                                        00848974
           EXEC CICS ASKTIME                                            00849074
              ABSTIME (WS-ABSTIME)                                      00849174
           END-EXEC.                                                    00849274
                                                                        00849374
           EXEC CICS FORMATTIME                                         00849474
              ABSTIME (WS-ABSTIME)                                      00849574
              DDMMYYYY (WS-FECHA) DATESEP(WS-SEP-DATE)                  00849674
           END-EXEC.                                                    00849774
                                                                        00849874
           MOVE WS-FECHA TO DATEO.                                      00849974
                                                                        00850074
       1400F-DATE-TIME. EXIT.                                           00851074
                                                                        00860074
      *---------------------------------------------------------------- 01732674
      * OPCION PF1 LISTADO DE CAJAS LIBRES.                             01732774
      *-----------------------------------------------------------------01732874
       2000I-LIS-CAJ-SAG-LIB.                                           01736074
                                                                        01737040
           MOVE  0  TO WS-CM-STATUS                                     01737166
                                                                        01737265
           MOVE 'L' TO WS-CM-ESTADO                                     01738061
                                                                        01740061
           EXEC CICS                                                    01741452
              SEND CONTROL ERASE                                        01741574
           END-EXEC                                                     01741652
                                                                        01741752
           EXEC CICS XCTL                                               01741852
              PROGRAM ('PCSAC254')                                      01741968
              COMMAREA (WS-COMMAREA)                                    01742064
           END-EXEC.                                                    01742152
                                                                        01742252
       2000F-LIS-CAJ-SAG-LIB. EXIT.                                     01742774
                                                                        01742852
      *---------------------------------------------------------------- 01742974
      * OPCION PF3 LISTADO DE CAJAS OCUPADAS.                           01743074
      *---------------------------------------------------------------- 01743174
       2100I-LIS-CAJ-SAG-OCU.                                           01743274
                                                                        01743352
           MOVE  0  TO WS-CM-STATUS                                     01743466
                                                                        01743565
           MOVE 'O' TO WS-CM-ESTADO                                     01743661
                                                                        01743761
           EXEC CICS                                                    01743852
              SEND CONTROL ERASE                                        01743974
           END-EXEC                                                     01744052
                                                                        01744152
           EXEC CICS XCTL                                               01744252
              PROGRAM ('PCSAC254')                                      01744368
              COMMAREA (WS-COMMAREA)                                    01744464
           END-EXEC.                                                    01744552
                                                                        01744752
       2100F-LIS-CAJ-SAG-OCU. EXIT.                                     01744874
                                                                        01744952
      *---------------------------------------------------------------- 01745074
      * PROCESO PARA UTILIZAR EL MODO PRE-CONVERSACIONAL.               01746074
      *---------------------------------------------------------------- 01747074
        9000I-RETURN-TRANSID.                                           01748074
                                                                        01749074
           EXEC CICS                                                    01750074
              RETURN                                                    01760074
              TRANSID  ('S354')                                         01770074
              COMMAREA (WS-COMMAREA)                                    01780074
              LENGTH(1)                                                 01790074
           END-EXEC.                                                    01800074
                                                                        01810074
        9000F-RETURN-TRANSID. EXIT.                                     01820074
                                                                        01830074
      *---------------------------------------------------------------- 01912974
      * VISUALIZAR MENSAJE EN PANTALLA.                                 01913074
      *---------------------------------------------------------------- 01913174
       9500I-VISUALIZAR-MENSAJE.                                        01913274
                                                                        01913374
           EXEC CICS                                                    01913474
              SEND CONTROL ERASE                                        01913574
           END-EXEC.                                                    01913674
                                                                        01913774
           MOVE WS-MAP-MSG TO MSSGO                                     01913877
                                                                        01913974
           EXEC CICS                                                    01914074
              SEND TEXT                                                 01914174
              FROM (WS-MAP-MSG)                                         01914277
           END-EXEC.                                                    01914374
                                                                        01914474
       9500F-VISUALIZAR-MENSAJE. EXIT.                                  01914574
                                                                        01914674
      *---------------------------------------------------------------- 02010074
      * PROCESO PARA VOLVER CON PF12.                                   02020074
      *---------------------------------------------------------------- 02030074
       9999I-VOLVER.                                                    02040076
                                                                        02050074
           EXEC CICS                                                    02060074
              SEND CONTROL ERASE                                        02070074
           END-EXEC.                                                    02080074
                                                                        02090074
           EXEC CICS                                                    02100074
              XCTL PROGRAM('PGMMEN54')                                  02110074
           END-EXEC.                                                    02120074
                                                                        02130074
       9999F-VOLVER. EXIT.                                              02140076
                                                                        02150074

