       IDENTIFICATION DIVISION.                                         00010000
       PROGRAM-ID. PGMMEN54.                                            00020000
      ******************************************************************00021065
      * SISTEMA..: CAJAS DE SEGURIAD                                   *00022065
      * TRANSACC.: T254                                                *00023065
      * VERSION..: 01                                         FEB 2025 *00024065
      * ANALISTAS: MARIO DEANDREIS / JUAN ALMEIDA.                     *00025065
      *                                                                *00027065
      * OBJETIVO.: MENU PRINICPAL DE CAJAS DE SEGURIDAD.               *00028065
      *                                                                *00029065
      ******************************************************************00029265
       DATA DIVISION.                                                   00030000
       FILE SECTION.                                                    00040000
                                                                        00043157
      ******************************************************************00043275
       WORKING-STORAGE SECTION.                                         00050000
      ******************************************************************00051004
                                                                        00052000
       01 WS-VARIABLES.                                                 00260000
          03 WS-MAP-01      PIC X(07)  VALUE 'MAP0254'.                 00270000
          03 WS-MAPSET-01   PIC X(07)  VALUE 'MAP0254'.                 00280000
          03 WS-LONG        PIC S9(04) COMP.                            00290000
          03 WS-ABSTIME     PIC S9(16) COMP VALUE +0.                   00300000
          03 WS-FECHA       PIC X(10)  VALUE SPACES.                    00310000
          03 WS-SEP-DATE    PIC X      VALUE '/'.                       00320000
          03 WS-RESP        PIC S9(04) COMP.                            00330000
          03 WS-MAP-MSG     PIC X(72).                                  00330175
          03 WS-COMMAREA    PIC 9      VALUE 1.                         00331065
                                                                        00340000
       01 WS-TIME.                                                      00343018
          03  WS-TIME-HH    PIC X(02).                                  00344018
          03  WS-TIME-NN    PIC X(02).                                  00345018
          03  WS-TIME-SS    PIC X(02).                                  00346018
          03  WS-TIME-TT    PIC X(02).                                  00347018
                                                                        00348018
      * MAP LAYOUT                                                      00350005
       COPY MAP0254.                                                    00360000
                                                                        00360105
      * ATTENTION IDENTIFIER LIST                                       00361005
       COPY DFHAID.                                                     00370000
                                                                        00371005
      * COMMONLY USED VALUES FOR ALL ATTRIBUTES                         00372005
       COPY DFHBMSCA.                                                   00380000
                                                                        00390000
       LINKAGE SECTION.                                                 00400040
       01 DFHCOMMAREA PIC X(160).                                       00401065
                                                                        00402065
      *---------------------------------------------------------------- 00403065
      *                                                                 00403165
      *---------------------------------------------------------------- 00404065
       PROCEDURE DIVISION.                                              00410000
       MAIN-PROGRAM.                                                    00420000
                                                                        00421000
           IF EIBCALEN = 0                                              00534065
              PERFORM 1000I-INICIALIZAR-MAP                             00690071
                 THRU 1000F-INICIALIZAR-MAP                             00700071
           END-IF.                                                      00702033
                                                                        00710033
           PERFORM 1100I-RECEIVE-MAP                                    00720033
              THRU 1100F-RECEIVE-MAP.                                   00730033
                                                                        00731033
           PERFORM 1200I-EVAL-TECLA-PULSADA                             00732065
              THRU 1200F-EVAL-TECLA-PULSADA.                            00733065
                                                                        00740033
       MAIN-PROGRAM-FINAL. EXIT.                                        00811665
                                                                        01100001
      *---------------------------------------------------------------- 01100965
      * INICIALIZAR EL MAPA DE LA PANTALLA.                             01101072
      *---------------------------------------------------------------- 01101165
       1000I-INICIALIZAR-MAP.                                           01101371
                                                                        01102033
           MOVE LOW-VALUE          TO MAP0254O                          01103061
           MOVE LENGTH OF MAP0254O TO WS-LONG                           01104061
           MOVE 'SELECCIONE UNA OPCION:' TO MSSGO                       01105079
           MOVE 'PGMMEN54'         TO PGMO                              01106061
           MOVE 'MAP0254'          TO MAPO                              01109061
           MOVE 'T254'             TO TRANO                             01109361
                                                                        01109633
           PERFORM 1400I-DATE-TIME                                      01109765
              THRU 1400F-DATE-TIME                                      01109865
                                                                        01109971
           PERFORM 1300I-SEND-MAP                                       01110071
              THRU 1300F-SEND-MAP                                       01110171
                                                                        01110233
           IF WS-RESP = DFHRESP(NORMAL)                                 01111365
              PERFORM 9000I-RETURN-TRANSID                              01111476
                 THRU 9000F-RETURN-TRANSID                              01111576
           ELSE                                                         01111665
              MOVE 'TRANS. T254 FINALIZADA C/ERROR' TO WS-MAP-MSG       01111776
              PERFORM 9999I-FINALIZAR                                   01111876
                 THRU 9999F-FINALIZAR                                   01111976
           END-IF.                                                      01112065
                                                                        01112165
       1000F-INICIALIZAR-MAP. EXIT.                                     01112271
                                                                        01112333
      *---------------------------------------------------------------- 01115965
      * RECIBIR EL MAPA DESDE LA PANTALLA.                              01116065
      *---------------------------------------------------------------- 01116165
       1100I-RECEIVE-MAP.                                               01116233
                                                                        01116333
           MOVE LENGTH OF MAP0254O TO WS-LONG                           01116433
                                                                        01116533
           EXEC CICS RECEIVE                                            01116633
              MAP (WS-MAP-01)                                           01116762
              MAPSET (WS-MAPSET-01)                                     01116862
              INTO   (MAP0254I)                                         01116962
              RESP   (WS-RESP)                                          01117062
           END-EXEC.                                                    01117133
                                                                        01117233
       1100F-RECEIVE-MAP. EXIT.                                         01117333
                                                                        01117433
      *---------------------------------------------------------------- 01117565
      * EVALUAR LA TECLA PULSADA POR EL OPERADOR.                       01117667
      *---------------------------------------------------------------- 01117765
       1200I-EVAL-TECLA-PULSADA.                                        01117865
                                                                        01117933
           EVALUATE EIBAID                                              01118233
                                                                        01118333
              WHEN  DFHPF1                                              01118465
                    PERFORM 1500I-ABMC-REL-CLTE-CAJA                    01118565
                       THRU 1500F-ABMC-REL-CLTE-CAJA                    01118665
                                                                        01118733
      *       WHEN  DFHPF3                                              01118856
      *             PERFORM 3500I-CRUD-AUT                              01118965
      *                THRU 3500F-CRUD-AUT                              01119065
                                                                        01119133
              WHEN  DFHPF5                                              01119265
                    PERFORM 5500I-ABMC-CAJA-SEG                         01119365
                       THRU 5500F-ABMC-CAJA-SEG                         01119465
                                                                        01119533
              WHEN  DFHPF7                                              01119665
                    PERFORM 7500I-VISITAS-CAJ-SEG                       01119765
                       THRU 7500F-VISITAS-CAJ-SEG                       01119865
                                                                        01119933
              WHEN  DFHPF12                                             01120065
                    MOVE ' T254 TRANSACCION FINALIZADA OK' TO           01120178
                         WS-MAP-MSG                                     01120278
                    PERFORM 9999I-FINALIZAR                             01120376
                       THRU 9999F-FINALIZAR                             01120476
                                                                        01120533
              WHEN  OTHER                                               01120665
                                                                        01120775
                    MOVE LOW-VALUE  TO MAP0254O                         01120865
                    MOVE 'TECLA PRESIONADA INVALIDA' TO MSSGO           01120976
                                                                        01121033
                    PERFORM 1400I-DATE-TIME                             01121169
                       THRU 1400F-DATE-TIME                             01121269
                                                                        01121333
                    PERFORM 1300I-SEND-MAP                              01121471
                       THRU 1300F-SEND-MAP                              01121571
                                                                        01121671
                                                                        01121976
                    PERFORM 9000I-RETURN-TRANSID                        01122376
                       THRU 9000F-RETURN-TRANSID                        01123076
                                                                        01124033
           END-EVALUATE.                                                01124333
                                                                        01124433
       1200F-EVAL-TECLA-PULSADA. EXIT.                                  01124565
                                                                        01124665
      *---------------------------------------------------------------- 01124771
      * ENVIAR EL MAPA A LA PANTALLA.                                   01124871
      *---------------------------------------------------------------- 01124971
       1300I-SEND-MAP.                                                  01125071
                                                                        01125171
           EXEC CICS SEND                                               01125271
              MAP (WS-MAP-01)                                           01125371
              MAPSET (WS-MAPSET-01)                                     01125471
              FROM (MAP0254O)                                           01125571
              LENGTH (WS-LONG)                                          01125671
              ERASE                                                     01125771
              FREEKB                                                    01125871
              RESP (WS-RESP)                                            01125971
           END-EXEC.                                                    01126071
                                                                        01126171
       1300F-SEND-MAP. EXIT.                                            01126271
                                                                        01126371
      *---------------------------------------------------------------- 01126465
      * RECUPERAR FECHA Y HORA DEL SISTEMA.                             01126565
      *---------------------------------------------------------------- 01126665
        1400I-DATE-TIME.                                                01126765
                                                                        01126865
           ACCEPT WS-TIME FROM TIME                                     01126965
                                                                        01127065
           MOVE 'HH:MM:SS:DD'  TO HOURO                                 01127165
                                                                        01127265
           MOVE WS-TIME(1:2) TO HOURO(1:2)                              01127365
           MOVE WS-TIME(3:2) TO HOURO(4:2)                              01127465
           MOVE WS-TIME(5:2) TO HOURO(7:2)                              01127565
           MOVE WS-TIME(7:2) TO HOURO(10:2)                             01127665
                                                                        01127765
           EXEC CICS ASKTIME                                            01127865
              ABSTIME (WS-ABSTIME)                                      01127965
           END-EXEC.                                                    01128065
                                                                        01128165
           EXEC CICS FORMATTIME                                         01128265
              ABSTIME (WS-ABSTIME)                                      01128365
              DDMMYYYY (WS-FECHA) DATESEP(WS-SEP-DATE)                  01128465
           END-EXEC.                                                    01128565
                                                                        01128665
           MOVE WS-FECHA TO DATEO.                                      01128765
                                                                        01128865
        1400F-DATE-TIME. EXIT.                                          01128965
                                                                        01129065
      *---------------------------------------------------------------- 01129165
      * OPCION PF1 ABMC RELACION CLIENTE/CAJA.                          01129265
      *---------------------------------------------------------------- 01129365
       1500I-ABMC-REL-CLTE-CAJA.                                        01129465
                                                                        01129503
           EXEC CICS                                                    01129601
              SEND CONTROL ERASE                                        01130001
           END-EXEC.                                                    01140001
                                                                        01141003
           EXEC CICS                                                    01181546
              XCTL PROGRAM('PCSAXT54')                                  01181665
           END-EXEC.                                                    01181746
                                                                        01181810
       1500F-ABMC-REL-CLTE-CAJA. EXIT.                                  01190065
                                                                        01191002
      *---------------------------------------------------------------- 01193065
      * OPCION PF3 AUTORIZADOS.                                         01194065
      *---------------------------------------------------------------- 01195065
      *3500I-AUTORIZADOS.                                               01200065
                                                                        01201069
      *    EXEC CICS                                                    01210056
      *       SEND CONTROL ERASE                                        01220056
      *    END-EXEC.                                                    01230056
                                                                        01231008
      *     EXEC CICS                                                   01271156
      *        XCTL PROGRAM('PCSAUT54')                                 01271256
      *     END-EXEC.                                                   01271356
                                                                        01271410
      * 3500F-AUTORIZADOS. EXIT.                                        01280065
                                                                        01282002
      *---------------------------------------------------------------- 01283065
      * OPCION PF5 ABMC CAJAS DE SEGURIDAD.                             01284067
      *---------------------------------------------------------------- 01285065
        5500I-ABMC-CAJA-SEG.                                            01290065
                                                                        01291002
           EXEC CICS                                                    01300001
              SEND CONTROL ERASE                                        01310001
           END-EXEC.                                                    01320001
                                                                        01321008
           EXEC CICS                                                    01361165
              XCTL PROGRAM('PCSACT54')                                  01361252
           END-EXEC.                                                    01361365
                                                                        01361410
        5500F-ABMC-CAJA-SEG. EXIT.                                      01370065
                                                                        01391002
      *---------------------------------------------------------------- 01392065
      * OPCION PF7 VISITAS A CAJAS DE SEGURIDAD.                        01393068
      *---------------------------------------------------------------- 01394065
        7500I-VISITAS-CAJ-SEG.                                          01400065
                                                                        01401002
           EXEC CICS                                                    01410001
              SEND CONTROL ERASE                                        01420001
           END-EXEC.                                                    01430001
                                                                        01431008
           EXEC CICS                                                    01471165
              XCTL PROGRAM('PCSVIS54')                                  01471265
           END-EXEC.                                                    01471365
                                                                        01471410
        7500F-VISITAS-CAJ-SEG. EXIT.                                    01480065
                                                                        01491002
      *---------------------------------------------------------------- 01492076
      * PROCESO PARA UTILIZAR EL MODO PRE-CONVERSACIONAL.               01493076
      *---------------------------------------------------------------- 01494076
        9000I-RETURN-TRANSID.                                           01495076
                                                                        01496076
           EXEC CICS                                                    01497076
              RETURN                                                    01498076
              TRANSID  ('T254')                                         01499076
              COMMAREA (WS-COMMAREA)                                    01500076
              LENGTH(1)                                                 01510076
            END-EXEC.                                                   01520076
                                                                        01530076
        9000F-RETURN-TRANSID. EXIT.                                     01540076
                                                                        01550076
      *---------------------------------------------------------------- 01756076
      * PROCESO DE FINALIZACION.                                        01757076
      *---------------------------------------------------------------- 01758076
        9999I-FINALIZAR.                                                01759076
                                                                        01760076
           MOVE WS-MAP-MSG TO MSSGO                                     01780076
                                                                        01790076
           EXEC CICS                                                    01800076
              SEND CONTROL ERASE                                        01810076
           END-EXEC.                                                    01820076
                                                                        01830076
           EXEC CICS                                                    01840076
              SEND TEXT                                                 01850076
              FROM (WS-MAP-MSG)                                         01860076
           END-EXEC.                                                    01870076
                                                                        01880076
           EXEC CICS                                                    01890076
              RETURN                                                    01900076
           END-EXEC.                                                    01910076
                                                                        01920076
        9999F-FINALIZAR. EXIT.                                          01930076
                                                                        01940076

