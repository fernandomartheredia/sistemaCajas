       IDENTIFICATION DIVISION.                                         00010000
       PROGRAM-ID. PCSAXT54.                                            00020042
      ******************************************************************00021069
      * SISTEMA..: CAJAS DE SEGURIAD                                   *00022069
      * TRANSACC.: S154                                                *00023069
      * VERSION..: 01                                         FEB 2025 *00024069
      * ANALISTAS: MARIO DEANDREIS / JUAN ALMEIDA.                     *00025069
      *                                                                *00027069
      * OBJETIVO.: MENU ABMC RELACION CLIENTE/CAJA.                    *00028069
      *                                                                *00029069
      ******************************************************************00029169
       DATA DIVISION.                                                   00030000
       FILE SECTION.                                                    00040000
                                                                        00040104
      ******************************************************************00041004
       WORKING-STORAGE SECTION.                                         00050000
      ******************************************************************00051004
                                                                        00052000
       01 WS-VARIABLES.                                                 00260000
          03 WS-MAP-01      PIC X(07)  VALUE 'MCAXT54'.                 00270055
          03 WS-MAPSET-01   PIC X(07)  VALUE 'MCAXT54'.                 00271068
          03 WS-LONG        PIC S9(04) COMP.                            00290000
          03 WS-ABSTIME     PIC S9(16) COMP VALUE +0.                   00300000
          03 WS-FECHA       PIC X(10)  VALUE SPACES.                    00310000
          03 WS-SEP-DATE    PIC X      VALUE '/'.                       00320000
          03 WS-RESP        PIC S9(04) COMP.                            00330000
          03 WS-MAP-MSG     PIC X(72).                                  00330179
          03 WS-COMMAREA    PIC 9      VALUE 1.                         00331071
                                                                        00340000
       01 WS-TIME.                                                      00343018
          03  WS-TIME-HH    PIC X(02).                                  00344018
          03  WS-TIME-NN    PIC X(02).                                  00345018
          03  WS-TIME-SS    PIC X(02).                                  00346018
          03  WS-TIME-TT    PIC X(02).                                  00347018
                                                                        00348018
      * MAP LAYOUT                                                      00350005
       COPY MCAXT54.                                                    00360055
                                                                        00360205
      * ATTENTION IDENTIFIER LIST                                       00361005
       COPY DFHAID.                                                     00370000
                                                                        00371005
      * COMMONLY USED VALUES FOR ALL ATTRIBUTES                         00372005
       COPY DFHBMSCA.                                                   00380000
                                                                        00400000
      *---------------------------------------------------------------- 00401069
      *                                                                 00402069
      *---------------------------------------------------------------- 00403069
       PROCEDURE DIVISION.                                              00410000
       MAIN-PROGRAM.                                                    00420000
                                                                        00421000
           IF EIBCALEN = 0                                              00540000
              PERFORM 1000I-INICIALIZAR-MAP                             00690071
                 THRU 1000F-INICIALIZAR-MAP                             00700071
           END-IF.                                                      00702033
                                                                        00710033
           PERFORM 1100I-RECEIVE-MAP                                    00720033
              THRU 1100F-RECEIVE-MAP.                                   00730070
                                                                        00731033
           PERFORM 1200I-EVAL-TECLA-PULSADA                             00732070
              THRU 1200F-EVAL-TECLA-PULSADA.                            00733070
                                                                        00740033
       MAIN-PROGRAM-FINAL. EXIT.                                        00750071
                                                                        00760071
      *---------------------------------------------------------------- 01100169
      * INICIALIZAR EL MAPA DE LA PANTALLA.                             01100271
      *---------------------------------------------------------------- 01100369
       1000I-INICIALIZAR-MAP.                                           01101071
                                                                        01102033
           MOVE LOW-VALUE          TO MCAXT54O                          01103070
           MOVE LENGTH OF MCAXT54O TO WS-LONG                           01104070
           MOVE 'SELECCIONE UNA OPCION:'                                01105080
                                   TO MSSGO OF MCAXT54O                 01105179
           MOVE 'PCSAXT54'         TO PGMO  OF MCAXT54O                 01106079
           MOVE 'MCAXT54'          TO MAPO  OF MCAXT54O                 01109079
           MOVE 'S154'             TO TRANO                             01109370
                                                                        01109533
           PERFORM 1400I-DATE-TIME                                      01109670
              THRU 1400F-DATE-TIME                                      01109770
                                                                        01109833
           PERFORM 1300I-SEND-MAP                                       01110171
              THRU 1300F-SEND-MAP                                       01110271
                                                                        01110371
           IF WS-RESP = DFHRESP(NORMAL)                                 01110471
              PERFORM 9000I-RETURN-TRANSID                              01110571
                 THRU 9000F-RETURN-TRANSID                              01110671
           ELSE                                                         01110971
              MOVE 'TRANS. S154 FINALIZADA C/ERROR' TO WS-MAP-MSG       01111079
              PERFORM 9500I-VISUALIZAR-MENSAJE                          01111171
                 THRU 9500F-VISUALIZAR-MENSAJE                          01111271
           END-IF.                                                      01112071
                                                                        01112171
       1000F-INICIALIZAR-MAP. EXIT.                                     01112271
                                                                        01112333
      *---------------------------------------------------------------- 01112469
      * RECIBIR EL MAPA DESDE LA PANTALLA.                              01112569
      *---------------------------------------------------------------- 01112669
       1100I-RECEIVE-MAP.                                               01112733
                                                                        01112833
           MOVE LENGTH OF MCAXT54O TO WS-LONG                           01112955
                                                                        01113033
           EXEC CICS RECEIVE                                            01113433
              MAP (WS-MAP-01)                                           01113570
              MAPSET (WS-MAPSET-01)                                     01113670
              INTO   (MCAXT54I)                                         01113770
              RESP   (WS-RESP)                                          01113870
           END-EXEC.                                                    01113933
                                                                        01114033
       1100F-RECEIVE-MAP. EXIT.                                         01114133
                                                                        01114233
      *---------------------------------------------------------------- 01114370
      * EVALUAR LA TECLA PULSADA POR EL OPERADOR.                       01114470
      *---------------------------------------------------------------- 01114570
       1200I-EVAL-TECLA-PULSADA.                                        01114670
                                                                        01114733
           EVALUATE EIBAID                                              01115033
                                                                        01115133
              WHEN  DFHPF1                                              01115233
                    PERFORM 3100I-ALTA-REL-CLI-CAJA                     01115370
                       THRU 3100F-ALTA-REL-CLI-CAJA                     01115470
                                                                        01115533
              WHEN  DFHPF3                                              01115833
                    PERFORM 3200I-BAJA-REL-CLI-CAJA                     01115970
                       THRU 3200F-BAJA-REL-CLI-CAJA                     01116070
                                                                        01116133
      *       WHEN   DFHPF5                                             01116457
      *              PERFORM 3400I-TECLA-ANU-INV                        01116570
      *                 THRU 3400F-TECLA-ANU-INV                        01116670
                                                                        01116733
              WHEN  DFHPF7                                              01117073
                    PERFORM 3300I-MOD-CTA-REL-CLI-CAJA                  01117173
                       THRU 3300F-MOD-CTA-REL-CLI-CAJA                  01117273
                                                                        01117345
              WHEN  DFHPF9                                              01117473
                    PERFORM 3500I-MOD-AUT-REL-CLI-CAJA                  01117573
                       THRU 3500F-MOD-AUT-REL-CLI-CAJA                  01117673
                                                                        01117733
              WHEN  DFHPF11                                             01117873
                    PERFORM 3600I-MOD-COMI-REL-CLI-CAJA                 01117973
                       THRU 3600F-MOD-COMI-REL-CLI-CAJA                 01118073
                                                                        01118145
              WHEN  DFHPF12                                             01118474
                    PERFORM 9999I-VOLVER                                01118573
                       THRU 9999F-VOLVER                                01118673
                                                                        01118733
             WHEN   OTHER                                               01119073
                                                                        01119170
                    MOVE LOW-VALUE   TO MCAXT54O                        01119273
                    MOVE 'TECLA PRESIONADA INVALIDA' TO                 01119379
                         MSSGO OF MCAXT54O                              01119479
                                                                        01119533
                    PERFORM 1400I-DATE-TIME                             01119673
                       THRU 1400F-DATE-TIME                             01119773
                                                                        01119833
                    PERFORM 1300I-SEND-MAP                              01119973
                       THRU 1300F-SEND-MAP                              01120073
                                                                        01120833
                    PERFORM 9000I-RETURN-TRANSID                        01122173
                       THRU 9000F-RETURN-TRANSID                        01122273
                                                                        01122433
           END-EVALUATE.                                                01122533
                                                                        01122633
       1200F-EVAL-TECLA-PULSADA. EXIT.                                  01122770
                                                                        01122833
      *---------------------------------------------------------------- 01122971
      * ENVIAR EL MAPA A LA PANTALLA.                                   01123071
      *---------------------------------------------------------------- 01123171
       1300I-SEND-MAP.                                                  01123271
                                                                        01123371
           EXEC CICS                                                    01124971
              SEND MAP (WS-MAP-01)                                      01125071
              MAPSET (WS-MAPSET-01)                                     01125171
              FROM (MCAXT54O)                                           01125271
              LENGTH (WS-LONG)                                          01125371
              ERASE                                                     01125471
              FREEKB                                                    01125571
              RESP (WS-RESP)                                            01125671
           END-EXEC.                                                    01125771
                                                                        01125871
       1300F-SEND-MAP. EXIT.                                            01125971
                                                                        01126071
      *---------------------------------------------------------------- 01126170
      * RECUPERAR FECHA Y HORA DEL SISTEMA.                             01126270
      *---------------------------------------------------------------- 01126370
        1400I-DATE-TIME.                                                01126470
                                                                        01126570
           ACCEPT WS-TIME FROM TIME                                     01126670
                                                                        01126770
           MOVE 'HH:MM:SS:DD'  TO HOURO                                 01126870
                                                                        01126970
           MOVE WS-TIME(1:2) TO HOURO(1:2)                              01127070
           MOVE WS-TIME(3:2) TO HOURO(4:2)                              01127170
           MOVE WS-TIME(5:2) TO HOURO(7:2)                              01127270
           MOVE WS-TIME(7:2) TO HOURO(10:2)                             01127370
                                                                        01127470
           EXEC CICS ASKTIME                                            01127570
              ABSTIME (WS-ABSTIME)                                      01127670
           END-EXEC.                                                    01127770
                                                                        01127870
           EXEC CICS FORMATTIME                                         01127970
              ABSTIME (WS-ABSTIME)                                      01128070
              DDMMYYYY (WS-FECHA) DATESEP(WS-SEP-DATE)                  01128170
           END-EXEC.                                                    01128270
                                                                        01128370
           MOVE WS-FECHA TO DATEO.                                      01128470
                                                                        01128570
        1400F-DATE-TIME. EXIT.                                          01128670
                                                                        01128770
      *---------------------------------------------------------------- 01128870
      * OPCION PF1 ALTA RELACION CLIENTE/CAJA.                          01128970
      *---------------------------------------------------------------- 01129070
       3100I-ALTA-REL-CLI-CAJA.                                         01129170
                                                                        01129270
           EXEC CICS                                                    01129371
              SEND CONTROL ERASE                                        01129471
           END-EXEC.                                                    01129571
                                                                        01129671
           EXEC CICS                                                    01129771
              XCTL PROGRAM('PCSAX554')                                  01129871
           END-EXEC.                                                    01129971
                                                                        01181810
       3100F-ALTA-REL-CLI-CAJA. EXIT.                                   01190070
                                                                        01192002
      *---------------------------------------------------------------- 01193070
      * OPCION PF3 BAJA RELACION CLIENTE/CAJA.                          01194070
      *---------------------------------------------------------------- 01195070
       3200I-BAJA-REL-CLI-CAJA.                                         01200070
                                                                        01201002
           EXEC CICS                                                    01210001
              SEND CONTROL ERASE                                        01220001
           END-EXEC.                                                    01230001
                                                                        01231008
           EXEC CICS                                                    01271144
              XCTL PROGRAM('PCSAX654')                                  01271251
           END-EXEC.                                                    01271344
                                                                        01271410
        3200F-BAJA-REL-CLI-CAJA. EXIT.                                  01280070
                                                                        01281002
      *---------------------------------------------------------------- 01283070
      * OPCION PF7 MODIFICACION CUENTA RELACION CLIENTE/CAJ             01284070
      *---------------------------------------------------------------- 01285070
        3300I-MOD-CTA-REL-CLI-CAJA.                                     01290070
                                                                        01291002
           EXEC CICS                                                    01300001
              SEND CONTROL ERASE                                        01310001
           END-EXEC.                                                    01320001
                                                                        01321008
           EXEC CICS                                                    01361149
              XCTL PROGRAM('PCSAX754')                                  01361270
           END-EXEC.                                                    01361349
                                                                        01361410
        3300F-MOD-CTA-REL-CLI-CAJA. EXIT.                               01370070
                                                                        01391002
      *---------------------------------------------------------------- 01392070
      * OPCION PF5 TECLA ANULADA/INVALIDA                               01393070
      *---------------------------------------------------------------- 01394070
      * 3400I-TECLA-ANU-INV.                                            01400070
                                                                        01401002
      *    EXEC CICS                                                    01410070
      *       SEND CONTROL ERASE                                        01420070
      *    END-EXEC.                                                    01430070
                                                                        01431008
      *    EXEC CICS                                                    01471170
      *       XCTL PROGRAM('PGMPRU54')                                  01471270
      *    END-EXEC.                                                    01471370
                                                                        01471410
      *    EXEC CICS                                                    01472070
      *       RETURN                                                    01473070
      *    END-EXEC.                                                    01474070
                                                                        01475008
      * 3400F-TECLA-ANU-INV. EXIT.                                      01480070
                                                                        01490001
      *---------------------------------------------------------------- 01491170
      * OPCION PF9 MODIFICACION AUTOR. RELACION CLIENTE/CAJA.           01491270
      *---------------------------------------------------------------- 01491370
        3500I-MOD-AUT-REL-CLI-CAJA.                                     01492070
                                                                        01493045
           EXEC CICS                                                    01494045
              SEND CONTROL ERASE                                        01495045
           END-EXEC.                                                    01496045
                                                                        01497045
           EXEC CICS                                                    01499448
              XCTL PROGRAM('PCSAU954')                                  01499570
           END-EXEC.                                                    01499648
                                                                        01499745
        3500F-MOD-AUT-REL-CLI-CAJA. EXIT.                               01500270
                                                                        01500345
      *---------------------------------------------------------------- 01500570
      * OPCION PF11 MODIFICACION COMIS. RELACION CLIENTE/CAJA.          01500670
      *---------------------------------------------------------------- 01500770
        3600I-MOD-COMI-REL-CLI-CAJA.                                    01500870
                                                                        01500945
           EXEC CICS                                                    01501045
              SEND CONTROL ERASE                                        01501145
           END-EXEC.                                                    01501245
                                                                        01501345
           EXEC CICS                                                    01501947
              XCTL PROGRAM('PGMMOD54')                                  01502070
           END-EXEC.                                                    01502147
                                                                        01502245
        3600F-MOD-COMI-REL-CLI-CAJA. EXIT.                              01502770
                                                                        01621002
      *---------------------------------------------------------------- 01622070
      * PROCESO PARA UTILIZAR EL MODO PRE-CONVERSACIONAL.               01623071
      *---------------------------------------------------------------- 01624070
        9000I-RETURN-TRANSID.                                           01630071
                                                                        01640001
           EXEC CICS                                                    01641071
              RETURN                                                    01642071
              TRANSID  ('S154')                                         01643071
              COMMAREA (WS-COMMAREA)                                    01644071
              LENGTH(1)                                                 01645071
           END-EXEC.                                                    01646071
                                                                        01647071
        9000F-RETURN-TRANSID. EXIT.                                     01750071
                                                                        01751002
      *---------------------------------------------------------------- 01751171
      * VISUALIZAR MENSAJE EN PANTALLA.                                 01751271
      *---------------------------------------------------------------- 01751371
        9500I-VISUALIZAR-MENSAJE.                                       01752071
                                                                        01752171
           EXEC CICS                                                    01752472
              SEND CONTROL ERASE                                        01752572
           END-EXEC.                                                    01752672
                                                                        01752771
           MOVE WS-MAP-MSG TO MSSGO                                     01752879
                                                                        01752971
           EXEC CICS                                                    01753072
              SEND TEXT                                                 01753172
              FROM (WS-MAP-MSG)                                         01753279
           END-EXEC.                                                    01753372
                                                                        01753671
        9500F-VISUALIZAR-MENSAJE. EXIT.                                 01753771
                                                                        01753871
      *---------------------------------------------------------------- 01753970
      * PROCESO PARA VOLVER CON PF12.                                   01754071
      *---------------------------------------------------------------- 01755070
       9999I-VOLVER.                                                    01760077
                                                                        01760161
           EXEC CICS                                                    01760261
              SEND CONTROL ERASE                                        01760361
           END-EXEC.                                                    01760461
                                                                        01760561
           EXEC CICS                                                    01760661
              XCTL PROGRAM('PGMMEN54')                                  01760761
           END-EXEC.                                                    01760861
                                                                        01761002
       9999F-VOLVER. EXIT.                                              01810077
                                                                        01820070

