       IDENTIFICATION DIVISION.                                         00010022
       PROGRAM-ID PCSAX554.                                             00020099
      ******************************************************************00021099
      * SISTEMA..: CAJAS DE SEGURIAD                                   *00022099
      * TRANSACC.: S554                                                *00023099
      * VERSION..: 01                                         FEB 2025 *00024099
      * ANALISTAS: MARIO DEANDREIS / JUAN ALMEIDA.                     *00025099
      *                                                                *00026099
      * OBJETIVO.: MENU ABMC RELACION CLIENTE/CAJA.                    *00028099
      *            OPCION PF1 ALTA RELACION CLIENTE/CAJA.              *00028199
      *                                                                *00029099
      ******************************************************************00029199
       DATA DIVISION.                                                   00030022
       FILE SECTION.                                                    00040022
       WORKING-STORAGE SECTION.                                         00050022
                                                                        00060022
       01 WS-DATASET.                                                   00070099
          03 WS-DATASET-PERSO         PIC X(08)  VALUE 'PERSONA'.       00650099
          03 WS-DATASET-PERSO-LEN     PIC S9(04) COMP VALUE 160.        00660099
          03 WS-DATASET-PERSO-KEY-LEN PIC S9(04) COMP VALUE 013.        00670099
          03 WS-DATASET-CAJA          PIC X(08)  VALUE 'MAECAJA'.       00690099
          03 WS-DATASET-CAJA-LEN      PIC S9(04) COMP VALUE 80.         00700099
          03 WS-DATASET-CAJA-KEY-LEN  PIC S9(04) COMP VALUE 003.        00710099
          03 WS-DATASET-RELA          PIC X(08)  VALUE 'RELACCS'.       00730099
          03 WS-DATASET-RELA-LEN      PIC S9(04) COMP VALUE 80.         00740099
          03 WS-DATASET-RELA-KEY-LEN  PIC S9(04) COMP VALUE 016.        00750099
                                                                        00760074
       01 WS-VARIABLES.                                                 00770022
          03 WS-MAP-00                PIC X(07)       VALUE 'MAP0154'.  00780099
          03 WS-MAP-01                PIC X(07)       VALUE 'MCSA554'.  00820099
          03 WS-MAPSET-01             PIC X(07)       VALUE 'MCSA554'.  00830099
          03 WS-SEND-MAP-LONG         PIC S9(04) COMP.                  00840099
          03 WS-COMAR-LONG            PIC S9(04) COMP.                  00841099
          03 WS-ABSTIME               PIC S9(16) COMP VALUE +0.         00850099
          03 WS-FECHA                 PIC X(10)       VALUE SPACES.     00860099
          03 WS-SEP-DATE              PIC X           VALUE '/'.        00870099
          03 WS-HORA                  PIC X(08)       VALUE SPACES.     00880099
          03 WS-SEP-HOUR              PIC X           VALUE ':'.        00890099
          03 WS-RESP                  PIC S9(04) COMP.                  00900099
          03 WS-RESP2                 PIC S9(04) COMP.                  00910099
          03 WS-ENTER                 PIC X VALUE ' '.                  00940099
          03 WS-MAP-MSG               PIC X(72).                        00941099
          03 WS-TIP-DOC               PIC X(02).                        00941199
          03 WS-TIP-DOCAUT            PIC X(02).                        00941399
          03 WS-LOW-VALUE             PIC X(60).                        00942099
                                                                        00942199
       01 WS-FECHA-VAL.                                                 00943099
          03 WS-DIA-A-VAL             PIC XX.                           00944099
          03 WS-MES-A-VAL             PIC XX.                           00945099
          03 WS-ANIO-A-VAL            PIC XXXX.                         00946099
          03 WS-ANIO-A-VAL-N REDEFINES WS-ANIO-A-VAL PIC 9999.          00947099
          03 WS-ANIO-A-VAL-RESU       PIC 9999.                         00947199
          03 WS-RESTO-VAL-4           PIC 99.                           00948099
          03 WS-RESTO-VAL-100         PIC 99.                           00949099
          03 WS-RESTO-VAL-400         PIC 99.                           00949199
                                                                        00950022
       01 WS-AUXILIARES.                                                00960033
          03 WS-AUX-TIPDOC            PIC XX    VALUE SPACES.           00970099
          03 WS-AUX-NRODOC            PIC 9(11) VALUE ZEROS.            00980099
          03 WS-AUX-FECHA.                                              00990074
             05 WS-ANIALT             PIC 9(04) VALUE ZEROS.            01000099
             05 WS-MESALT             PIC 9(02) VALUE ZEROS.            01010099
             05 WS-DIAALT             PIC 9(02) VALUE ZEROS.            01020099
          03 WS-AUX-NUMBOX            PIC 9(03) VALUE ZEROS.            01030099
                                                                        01116099
       01 WS-COMMAREA.                                                  01120022
          03 WS-COMMAREA-AUX.                                           01121099
             05 WS-COMAR-TIP-NRO-DOC.                                   01130099
                07 WS-COMAR-TIPDOC    PIC X(02).                        01140099
                07 WS-COMAR-NRODOC    PIC 9(11).                        01150099
             05 WS-COMAR-CAJA         PIC 9(03).                        01160099
          03 WS-COMAR-DATOS.                                            01161099
             05 WS-COMAR-NUMCTA       PIC 9(05).                        01162099
             05 WS-COMAR-TDOCAUT      PIC X(02).                        01163099
             05 WS-COMAR-NDOCAUT      PIC 9(11).                        01164099
             05 WS-COMAR-PORCOMI      PIC 9(03).                        01165099
             05 WS-COMAR-DAY          PIC 9(02).                        01166099
             05 WS-COMAR-MONTH        PIC 9(02).                        01167099
             05 WS-COMAR-YEAR         PIC 9(04).                        01168099
          03 WS-PASO-PANTALLA         PIC 9(01).                        01170099
                                                                        01180060
       01 WS-TIP-NRO-DOC-AUX.                                           01181099
          03 WS-TIPDOC-AUX            PIC X(02).                        01183099
          03 WS-NRODOC-AUX            PIC 9(11).                        01184099
                                                                        01185099
       COPY MCSA554.                                                    01300099
       COPY DFHBMSCA.                                                   01310027
       COPY DFHAID.                                                     01320022
       COPY CPPERSON.                                                   01330074
       COPY CSCAJA.                                                     01340074
       COPY CSRELAC.                                                    01350074
                                                                        01360022
       LINKAGE SECTION.                                                 01370022
                                                                        01380022
         01 DFHCOMMAREA PIC X(50).                                      01390099
                                                                        01400022
      *---------------------------------------------------------------- 01401099
      *                                                                 01402099
      *---------------------------------------------------------------- 01403099
       PROCEDURE DIVISION USING DFHCOMMAREA.                            01410054
       MAIN-PROGRAM.                                                    01430099
                                                                        01431099
           MOVE DFHCOMMAREA TO WS-COMMAREA.                             01431299
           MOVE LOW-VALUE   TO WS-LOW-VALUE.                            01431399
           MOVE LENGTH OF MCSA554O TO WS-SEND-MAP-LONG.                 01431599
                                                                        01431699
           IF EIBCALEN = 0                                              01432099
              PERFORM 1000I-INICIALIZAR-MAP                             01432199
                 THRU 1000F-INICIALIZAR-MAP                             01432299
           END-IF.                                                      01432399
                                                                        01432499
           PERFORM 1100I-RECEIVE-MAP                                    01432599
              THRU 1100F-RECEIVE-MAP.                                   01432699
                                                                        01432799
      *    MOVE WS-PASO-PANTALLA TO WS-MAP-MSG                          01432899
      *    MOVE 'PRUEBA'         TO WS-MAP-MSG                          01432999
      *    PERFORM 9900I-VISUALIZAR-ERROR                               01433299
      *       THRU 9900F-VISUALIZAR-ERROR                               01433399
                                                                        01433499
           EVALUATE WS-PASO-PANTALLA                                    01433599
              WHEN  2                                                   01433699
                 PERFORM 1210I-COMAR-A-PAN-CLA                          01433799
                    THRU 1210F-COMAR-A-PAN-CLA                          01433899
                 PERFORM 1500I-PROTEGER-CAMPOS-CLA                      01433999
                    THRU 1500F-PROTEGER-CAMPOS-CLA                      01434099
                 PERFORM 1220I-EVAL-TECLA-PART2                         01434199
                    THRU 1220F-EVAL-TECLA-PART2                         01434299
              WHEN  3                                                   01434399
                 PERFORM 1210I-COMAR-A-PAN-CLA                          01434499
                    THRU 1210F-COMAR-A-PAN-CLA                          01434599
                 PERFORM 1230I-COMAR-A-PAN-DAT                          01434699
                    THRU 1230F-COMAR-A-PAN-DAT                          01434799
                 PERFORM 1240I-EVAL-TECLA-CONF                          01434899
                    THRU 1240F-EVAL-TECLA-CONF                          01434999
              WHEN OTHER                                                01435099
                 PERFORM 1190I-INICIALIZAR-PANT1                        01435199
                    THRU 1190F-INICIALIZAR-PANT1                        01435299
                 PERFORM 1200I-EVAL-TECLA-PART1                         01435399
                    THRU 1200F-EVAL-TECLA-PART1                         01435499
           END-EVALUATE.                                                01435599
                                                                        01435699
       MAIN-PROGRAM-FINAL. EXIT.                                        01435799
                                                                        01435899
      *---------------------------------------------------------------- 01435999
      * INICIALIZAR EL MAPA DE LA PANTALLA.                             01436099
      *---------------------------------------------------------------- 01436199
       1000I-INICIALIZAR-MAP.                                           01436299
                                                                        01437099
           MOVE LOW-VALUES TO WS-COMMAREA                               01437499
           MOVE LOW-VALUE  TO MCSA554O                                  01437699
           MOVE LOW-VALUE  TO MCSA554I                                  01437799
           MOVE -1         TO TIPDOCL                                   01437899
           MOVE 1          TO WS-PASO-PANTALLA                          01437999
                                                                        01438099
           PERFORM 1400I-DATE-TIME                                      01439699
              THRU 1400F-DATE-TIME                                      01439799
                                                                        01439899
           MOVE 'INGRESE LOS DATOS Y PRESIONE ENTER' TO                 01440099
                MSSGO OF MCSA554O                                       01440199
                                                                        01440299
           PERFORM 1190I-INICIALIZAR-PANT1                              01440399
              THRU 1190F-INICIALIZAR-PANT1                              01440499
                                                                        01440799
           PERFORM 1300I-SEND-MAP                                       01441199
              THRU 1300F-SEND-MAP                                       01441299
                                                                        01441399
           IF WS-RESP  = DFHRESP(NORMAL)                                01441499
              PERFORM 9000I-RETURN-TRANSID                              01441599
                 THRU 9000F-RETURN-TRANSID                              01441699
           ELSE                                                         01441799
              MOVE 'TRANS. S554 FINALIZADA C/ERROR' TO WS-MAP-MSG       01441899
              PERFORM 9900I-VISUALIZAR-ERROR                            01441999
                 THRU 9900F-VISUALIZAR-ERROR                            01442099
           END-IF.                                                      01442199
                                                                        01442299
       1000F-INICIALIZAR-MAP. EXIT.                                     01442399
                                                                        01442499
      *---------------------------------------------------------------- 01442599
      * RECIBIR EL MAPA DESDE LA PANTALLA.                              01442699
      *---------------------------------------------------------------- 01442799
       1100I-RECEIVE-MAP.                                               01442899
                                                                        01442999
           EXEC CICS RECEIVE                                            01443099
              MAP    (WS-MAP-01)                                        01443199
              MAPSET (WS-MAPSET-01)                                     01444099
              INTO   (MCSA554I)                                         01445099
              RESP   (WS-RESP)                                          01446099
              RESP2  (WS-RESP2)                                         01447099
           END-EXEC.                                                    01448099
                                                                        01449099
       1100F-RECEIVE-MAP. EXIT.                                         01450099
                                                                        01460099
      *---------------------------------------------------------------- 01470099
      * INICIALIZAR LOS CAMPOS CLAVES Y DE INGRESO DE DATOS.            01480099
      *---------------------------------------------------------------- 01490099
       1190I-INICIALIZAR-PANT1.                                         01500099
                                                                        01510099
           PERFORM 1520I-DESPROTEGER-CAMPOS-CLA                         01580199
              THRU 1520F-DESPROTEGER-CAMPOS-CLA                         01580299
                                                                        01580399
           PERFORM 1540I-OCULTAR-CAMPOS-DAT                             01581099
              THRU 1540F-OCULTAR-CAMPOS-DAT.                            01582099
                                                                        01610099
       1190F-INICIALIZAR-PANT1. EXIT.                                   01620099
                                                                        01630099
      *---------------------------------------------------------------- 01810099
      * EVALUAR TECLA EN EL INGRESO DE LOS CAMPOS CLAVES DE LA PARTE 1. 01820099
      *---------------------------------------------------------------- 01830099
       1200I-EVAL-TECLA-PART1.                                          01840099
                                                                        01850022
           MOVE DFHDFHI TO TECPF5F.                                     01851099
                                                                        01852099
           EVALUATE EIBAID                                              01860099
                                                                        01870099
              WHEN DFHENTER                                             01880099
                 PERFORM 1510I-PAN-A-COMAR-CLA                          01883099
                    THRU 1510F-PAN-A-COMAR-CLA                          01884099
                 PERFORM 2000I-VALIDAR-CAMPOS-CLAVES                    01890099
                    THRU 2000F-VALIDAR-CAMPOS-CLAVES                    01900099
                                                                        01901099
              WHEN DFHPF5                                               01910099
                 PERFORM 1530I-BLANQUEAR-CAMPOS-CLA                     01920099
                    THRU 1530F-BLANQUEAR-CAMPOS-CLA                     01930099
                 PERFORM 1190I-INICIALIZAR-PANT1                        01931499
                    THRU 1190F-INICIALIZAR-PANT1                        01931599
                 PERFORM 1210I-COMAR-A-PAN-CLA                          01931699
                    THRU 1210F-COMAR-A-PAN-CLA                          01931799
                 MOVE -1 TO TIPDOCL                                     01934099
                 MOVE 1  TO WS-PASO-PANTALLA                            01934199
                 MOVE 'INGRESE LOS DATOS Y PRESIONE ENTER' TO           01935099
                      MSSGO OF MCSA554O                                 01935199
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       01936099
                    THRU 9500F-VISUALIZAR-MENSAJE                       01937099
                                                                        01938099
              WHEN DFHPF12                                              01940099
                 PERFORM 9999I-VOLVER THRU 9999F-VOLVER                 01950099
                                                                        01950199
              WHEN OTHER                                                01970099
                 PERFORM 1510I-PAN-A-COMAR-CLA                          01981199
                    THRU 1510F-PAN-A-COMAR-CLA                          01981299
                 MOVE -1 TO TIPDOCL                                     01981399
                 MOVE 1  TO WS-PASO-PANTALLA                            01981499
                 PERFORM 1190I-INICIALIZAR-PANT1                        01981599
                    THRU 1190F-INICIALIZAR-PANT1                        01981699
                 MOVE 'TECLA PRESIONADA INVALIDA!' TO                   01982099
                      MSSGO  OF MCSA554O                                01990099
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       01991199
                    THRU 9500F-VISUALIZAR-MENSAJE                       01991299
           END-EVALUATE.                                                02070299
                                                                        02071099
       1200F-EVAL-TECLA-PART1. EXIT.                                    02100099
                                                                        02110022
      *---------------------------------------------------------------- 02120099
      * RESPALDAR LOS CAMPOS CLAVES DESDE LA COMMAREA EN LOS DE INPUT.  02121099
      *---------------------------------------------------------------- 02121199
       1210I-COMAR-A-PAN-CLA.                                           02121299
                                                                        02121399
           MOVE WS-COMAR-TIPDOC TO TIPDOCI  OF MCSA554I                 02122299
                                   TIPDOCO  OF MCSA554O                 02122399
           MOVE WS-COMAR-NRODOC TO NRODOCI  OF MCSA554I                 02122499
                                   NRODOCO  OF MCSA554O                 02122599
           MOVE WS-COMAR-CAJA   TO NUMBOXI  OF MCSA554I                 02122699
                                   NUMBOXO  OF MCSA554O.                02123099
                                                                        02125099
       1210F-COMAR-A-PAN-CLA. EXIT.                                     02125699
                                                                        02125799
      *---------------------------------------------------------------- 02125899
      * EVALUAR TECLA EN EL INGRESO DE LOS CAMPOS DE DATOS PARA PARTE 2 02125999
      *---------------------------------------------------------------- 02126099
       1220I-EVAL-TECLA-PART2.                                          02126199
                                                                        02126299
           MOVE DFHDFHI TO TECPF5F.                                     02126399
                                                                        02126499
           EVALUATE EIBAID                                              02126599
                                                                        02126699
              WHEN DFHENTER                                             02126799
                 PERFORM 1510I-PAN-A-COMAR-CLA                          02126899
                    THRU 1510F-PAN-A-COMAR-CLA                          02126999
                 PERFORM 1550I-PAN-A-COMAR-DAT                          02127099
                    THRU 1550F-PAN-A-COMAR-DAT                          02127199
                 PERFORM 2100I-VALIDAR-CAMPOS-DAT                       02127299
                    THRU 2100F-VALIDAR-CAMPOS-DAT                       02127399
                                                                        02127499
              WHEN DFHPF5                                               02127599
                 PERFORM 1570I-BLANQUEAR-CAMPOS-DAT                     02127699
                    THRU 1570F-BLANQUEAR-CAMPOS-DAT                     02127799
                 PERFORM 1230I-COMAR-A-PAN-DAT                          02128599
                    THRU 1230F-COMAR-A-PAN-DAT                          02128699
                 PERFORM 1210I-COMAR-A-PAN-CLA                          02128899
                    THRU 1210F-COMAR-A-PAN-CLA                          02128999
                 PERFORM 1500I-PROTEGER-CAMPOS-CLA                      02129099
                    THRU 1500F-PROTEGER-CAMPOS-CLA                      02129199
                 MOVE -1 TO NUMCTAL                                     02129299
                 MOVE 2  TO WS-PASO-PANTALLA                            02129399
                 MOVE 'INGRESE LOS DATOS Y PRESIONE ENTER' TO           02129499
                      MSSGO OF MCSA554O                                 02129599
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       02129699
                    THRU 9500F-VISUALIZAR-MENSAJE                       02129799
                                                                        02129899
              WHEN DFHPF12                                              02129999
                 MOVE 1  TO WS-PASO-PANTALLA                            02130099
                 MOVE -1 TO TIPDOCL                                     02130199
                 PERFORM 1520I-DESPROTEGER-CAMPOS-CLA                   02130299
                    THRU 1520F-DESPROTEGER-CAMPOS-CLA                   02130399
                 PERFORM 1540I-OCULTAR-CAMPOS-DAT                       02130499
                    THRU 1540F-OCULTAR-CAMPOS-DAT                       02130599
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       02130699
                    THRU 9500F-VISUALIZAR-MENSAJE                       02130799
                                                                        02130899
              WHEN OTHER                                                02130999
                 PERFORM 1510I-PAN-A-COMAR-CLA                          02131099
                    THRU 1510F-PAN-A-COMAR-CLA                          02131199
                 PERFORM 1550I-PAN-A-COMAR-DAT                          02131299
                    THRU 1550F-PAN-A-COMAR-DAT                          02131399
                 MOVE -1 TO NUMCTAL                                     02131499
                 MOVE 2  TO WS-PASO-PANTALLA                            02131599
                 MOVE 'TECLA PRESIONADA INVALIDA!' TO                   02131699
                      MSSGO  OF MCSA554O                                02131799
                 PERFORM 1510I-PAN-A-COMAR-CLA                          02131899
                    THRU 1510F-PAN-A-COMAR-CLA                          02131999
                 PERFORM 1210I-COMAR-A-PAN-CLA                          02132099
                    THRU 1210F-COMAR-A-PAN-CLA                          02132199
                 PERFORM 1500I-PROTEGER-CAMPOS-CLA                      02132299
                    THRU 1500F-PROTEGER-CAMPOS-CLA                      02132399
                 PERFORM 1230I-COMAR-A-PAN-DAT                          02132499
                    THRU 1230F-COMAR-A-PAN-DAT                          02132599
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       02132699
                    THRU 9500F-VISUALIZAR-MENSAJE                       02132799
           END-EVALUATE.                                                02132899
                                                                        02132999
       1220F-EVAL-TECLA-PART2. EXIT.                                    02133099
                                                                        02133199
      *---------------------------------------------------------------- 02133299
      * RESPALDAR LOS CAMPOS DE DATOS DESDE LA COMMAREA EN LOS DE INPUT 02133399
      *---------------------------------------------------------------- 02133499
       1230I-COMAR-A-PAN-DAT.                                           02133599
                                                                        02133699
           MOVE WS-COMAR-NUMCTA  TO NUMCTAI  OF MCSA554I                02133799
                                    NUMCTAO  OF MCSA554O                02133899
           MOVE WS-COMAR-TDOCAUT TO TDOCAUTI OF MCSA554I                02133999
                                    TDOCAUTO OF MCSA554O                02134099
           MOVE WS-COMAR-NDOCAUT TO NDOCAUTI OF MCSA554I                02134199
                                    NDOCAUTO OF MCSA554O                02134299
           MOVE WS-COMAR-PORCOMI TO PORCOMII OF MCSA554I                02134399
                                    PORCOMIO OF MCSA554O                02134499
           MOVE WS-COMAR-DAY     TO DAYI     OF MCSA554I                02134599
                                    DAYO     OF MCSA554O                02134699
           MOVE WS-COMAR-MONTH   TO MONTHI   OF MCSA554I                02134799
                                    MONTHO   OF MCSA554O                02134899
           MOVE WS-COMAR-YEAR    TO YEARI    OF MCSA554I                02134999
                                    YEARO    OF MCSA554O.               02135099
                                                                        02135199
       1230F-COMAR-A-PAN-DAT. EXIT.                                     02135299
                                                                        02135399
      *---------------------------------------------------------------- 02135499
      * EVALUAR TECLA EN LA CONFIRMACION DE DATOS PARA LA PARTE DE CONF 02135599
      *---------------------------------------------------------------- 02135699
       1240I-EVAL-TECLA-CONF.                                           02135799
                                                                        02135899
           MOVE DFHPROTN TO TECPF5F                                     02135999
                                                                        02136099
           EVALUATE EIBAID                                              02136199
                                                                        02136299
              WHEN DFHPF10                                              02136399
                 PERFORM 1510I-PAN-A-COMAR-CLA                          02136499
                    THRU 1510F-PAN-A-COMAR-CLA                          02136599
                 PERFORM 3000I-PROCESO-ALTA                             02136699
                    THRU 3000F-PROCESO-ALTA                             02136799
                                                                        02136899
              WHEN DFHPF12                                              02136999
                 MOVE -1 TO NUMCTAL                                     02137099
                 MOVE 2  TO WS-PASO-PANTALLA                            02137199
                 MOVE DFHDFHI TO TECPF5F                                02137299
                 PERFORM 1210I-COMAR-A-PAN-CLA                          02137399
                    THRU 1210F-COMAR-A-PAN-CLA                          02137499
                 PERFORM 1500I-PROTEGER-CAMPOS-CLA                      02137599
                    THRU 1500F-PROTEGER-CAMPOS-CLA                      02137699
                 PERFORM 1560I-MOSTRAR-CAMPOS-DAT                       02137799
                    THRU 1560F-MOSTRAR-CAMPOS-DAT                       02137899
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       02137999
                    THRU 9500F-VISUALIZAR-MENSAJE                       02138099
                                                                        02138199
              WHEN OTHER                                                02138299
                 MOVE DFHPROTN TO TECPF5F                               02138399
                 PERFORM 1210I-COMAR-A-PAN-CLA                          02138499
                    THRU 1210F-COMAR-A-PAN-CLA                          02138599
                 PERFORM 1500I-PROTEGER-CAMPOS-CLA                      02138699
                    THRU 1500F-PROTEGER-CAMPOS-CLA                      02138799
                 PERFORM 1580I-PROTEGER-CAMPOS-DAT                      02138899
                    THRU 1580F-PROTEGER-CAMPOS-DAT                      02138999
                 MOVE 3  TO WS-PASO-PANTALLA                            02139099
                 MOVE 'TECLA PRESIONADA INVALIDA!' TO                   02139199
                      MSSGO  OF MCSA554O                                02139299
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       02139399
                    THRU 9500F-VISUALIZAR-MENSAJE                       02139499
           END-EVALUATE.                                                02139599
                                                                        02139699
       1240F-EVAL-TECLA-CONF. EXIT.                                     02139799
                                                                        02139899
      *---------------------------------------------------------------- 02139999
      * ENVIAR EL MAPA A LA PANTALLA.                                   02140099
      *---------------------------------------------------------------- 02140199
       1300I-SEND-MAP.                                                  02140299
                                                                        02140399
           EXEC CICS SEND                                               02140499
              MAP    (WS-MAP-01)                                        02140599
              MAPSET (WS-MAPSET-01)                                     02140699
              FROM   (MCSA554O)                                         02140799
              LENGTH (WS-SEND-MAP-LONG)                                 02140899
              ERASE                                                     02140999
              FREEKB                                                    02141099
              RESP   (WS-RESP)                                          02141199
              CURSOR                                                    02141299
           END-EXEC.                                                    02141399
                                                                        02141499
       1300F-SEND-MAP. EXIT.                                            02141599
                                                                        02141699
      *---------------------------------------------------------------- 02141799
      * RECUPERAR FECHA Y HORA DEL SISTEMA.                             02141899
      *---------------------------------------------------------------- 02141999
       1400I-DATE-TIME.                                                 02142099
                                                                        02142199
           EXEC CICS  ASKTIME                                           02142299
              ABSTIME (WS-ABSTIME)                                      02142399
           END-EXEC.                                                    02142499
                                                                        02142599
           EXEC CICS   FORMATTIME                                       02142699
              ABSTIME  (WS-ABSTIME)                                     02142799
              DDMMYYYY (WS-FECHA) DATESEP(WS-SEP-DATE)                  02142899
              TIME     (WS-HORA) TIMESEP(WS-SEP-HOUR)                   02142999
           END-EXEC.                                                    02143099
                                                                        02143199
           MOVE WS-FECHA TO SYSDATEO OF MCSA554O.                       02143299
           MOVE WS-HORA  TO SYSTIMEO OF MCSA554O.                       02143399
                                                                        02143499
       1400F-DATE-TIME. EXIT.                                           02143599
                                                                        02143699
      *---------------------------------------------------------------- 02143799
      * PROTEGER CAMPOS DE PANTALLA QUE FORMAN LA CLAVE.                02143899
      *---------------------------------------------------------------- 02143999
       1500I-PROTEGER-CAMPOS-CLA.                                       02144099
                                                                        02144199
           MOVE DFHPROTI TO TIPDOCF                                     02145299
           MOVE DFHPROTI TO NRODOCF                                     02145399
           MOVE DFHPROTI TO NUMBOXF.                                    02145499
                                                                        02145699
       1500F-PROTEGER-CAMPOS-CLA. EXIT.                                 02145799
                                                                        02145899
      *---------------------------------------------------------------- 02145999
      * RESTARURAR LOS CAMPOS CLAVES DESDE LOS DE INPUT A LA COMMAREA.  02146099
      *---------------------------------------------------------------- 02146199
       1510I-PAN-A-COMAR-CLA.                                           02146299
                                                                        02146399
           MOVE TIPDOCI OF MCSA554I TO WS-COMAR-TIPDOC                  02146499
           MOVE NRODOCI OF MCSA554I TO WS-COMAR-NRODOC                  02146599
           MOVE NUMBOXI OF MCSA554I TO WS-COMAR-CAJA.                   02146699
                                                                        02146799
       1510F-PAN-A-COMAR-CLA. EXIT.                                     02146899
                                                                        02146999
      *---------------------------------------------------------------- 02147099
      * DEPROTEGER CAMPOS DE PANTALLA QUE FORMAN LA CLAVE.              02147199
      *---------------------------------------------------------------- 02147299
       1520I-DESPROTEGER-CAMPOS-CLA.                                    02147399
                                                                        02147499
           MOVE DFHDFHI TO TIPDOCF                                      02147599
           MOVE DFHDFHI TO NRODOCF                                      02147699
           MOVE DFHDFHI TO NUMBOXF.                                     02147799
                                                                        02147899
       1520F-DESPROTEGER-CAMPOS-CLA. EXIT.                              02147999
                                                                        02148099
      *---------------------------------------------------------------- 02148199
      * BLANQUEAR CAMPOS DE DATOS DE PANTALLA.                          02148299
      *---------------------------------------------------------------- 02148399
       1530I-BLANQUEAR-CAMPOS-CLA.                                      02148499
                                                                        02148599
           MOVE WS-LOW-VALUE(1: 2)  TO WS-COMAR-TIPDOC                  02148699
           MOVE WS-LOW-VALUE(1: 11) TO WS-COMAR-NRODOC                  02148799
           MOVE WS-LOW-VALUE(1: 3)  TO WS-COMAR-CAJA.                   02148899
                                                                        02148999
       1530F-BLANQUEAR-CAMPOS-CLA. EXIT.                                02149099
                                                                        02149199
      *---------------------------------------------------------------- 02149299
      * OCULTAR CAMPOS DE DATOS DE PANTALLA.                            02149399
      *---------------------------------------------------------------- 02149499
       1540I-OCULTAR-CAMPOS-DAT.                                        02149599
                                                                        02149699
           MOVE DFHPROTN TO NROCTAF                                     02149799
           MOVE DFHPROTN TO NUMCTAF                                     02149899
           MOVE DFHPROTN TO TDOCAUF                                     02149999
           MOVE DFHPROTN TO TDOCAUTF                                    02150099
           MOVE DFHPROTN TO NDOCAUF                                     02150199
           MOVE DFHPROTN TO NDOCAUTF                                    02150299
           MOVE DFHPROTN TO PORCOMF                                     02150399
           MOVE DFHPROTN TO PORCOMIF                                    02150499
           MOVE DFHPROTN TO DIAF                                        02150599
           MOVE DFHPROTN TO DAYF                                        02150699
           MOVE DFHPROTN TO MESF                                        02150799
           MOVE DFHPROTN TO MONTHF                                      02150899
           MOVE DFHPROTN TO ANIOF                                       02150999
           MOVE DFHPROTN TO YEARF.                                      02151099
                                                                        02151199
       1540F-OCULTAR-CAMPOS-DAT. EXIT.                                  02151299
                                                                        02151399
      *---------------------------------------------------------------- 02151499
      * RESTARURAR LOS CAMPOS DE DATOS DESDE LOS DE INPUT A LA COMMAREA 02151599
      *---------------------------------------------------------------- 02151699
       1550I-PAN-A-COMAR-DAT.                                           02151799
                                                                        02151899
           MOVE NUMCTAI  OF MCSA554I TO WS-COMAR-NUMCTA                 02151999
           MOVE TDOCAUTI OF MCSA554I TO WS-COMAR-TDOCAUT                02152099
           MOVE NDOCAUTI OF MCSA554I TO WS-COMAR-NDOCAUT                02152199
           MOVE PORCOMII OF MCSA554I TO WS-COMAR-PORCOMI                02152299
           MOVE DAYI     OF MCSA554I TO WS-COMAR-DAY                    02152399
           MOVE MONTHI   OF MCSA554I TO WS-COMAR-MONTH                  02152499
           MOVE YEARI    OF MCSA554I TO WS-COMAR-YEAR.                  02152599
                                                                        02152699
       1550F-PAN-A-COMAR-DAT. EXIT.                                     02152799
                                                                        02152899
      *---------------------------------------------------------------- 02152999
      * VISUALIZAR CAMPOS DE DATOS DE PANTALLA.                         02153099
      *---------------------------------------------------------------- 02153199
       1560I-MOSTRAR-CAMPOS-DAT.                                        02153299
                                                                        02153399
           MOVE DFHDFHI TO NROCTAF                                      02153499
           MOVE DFHDFHI TO NUMCTAF                                      02153599
           MOVE DFHDFHI TO TDOCAUF                                      02153699
           MOVE DFHDFHI TO TDOCAUTF                                     02153799
           MOVE DFHDFHI TO NDOCAUF                                      02153899
           MOVE DFHDFHI TO NDOCAUTF                                     02153999
           MOVE DFHDFHI TO PORCOMF                                      02154099
           MOVE DFHDFHI TO PORCOMIF                                     02154199
           MOVE DFHDFHI TO DIAF                                         02154299
           MOVE DFHDFHI TO DAYF                                         02154399
           MOVE DFHDFHI TO MESF                                         02154499
           MOVE DFHDFHI TO MONTHF                                       02154599
           MOVE DFHDFHI TO ANIOF                                        02154699
           MOVE DFHDFHI TO YEARF.                                       02154799
                                                                        02154899
       1560F-MOSTRAR-CAMPOS-DAT. EXIT.                                  02155099
                                                                        02156599
      *---------------------------------------------------------------- 02156699
      * BLANQUEAR CAMPOS DE DATOS DE PANTALLA.                          02156799
      *---------------------------------------------------------------- 02156899
       1570I-BLANQUEAR-CAMPOS-DAT.                                      02156999
                                                                        02157099
           MOVE WS-LOW-VALUE(1: 5)  TO WS-COMAR-NUMCTA                  02157199
           MOVE WS-LOW-VALUE(1: 2)  TO WS-COMAR-TDOCAUT                 02157299
           MOVE WS-LOW-VALUE(1: 11) TO WS-COMAR-NDOCAUT                 02157399
           MOVE WS-LOW-VALUE(1: 3)  TO WS-COMAR-PORCOMI                 02157499
           MOVE WS-LOW-VALUE(1: 2)  TO WS-COMAR-DAY                     02157599
           MOVE WS-LOW-VALUE(1: 2)  TO WS-COMAR-MONTH                   02157699
           MOVE WS-LOW-VALUE(1: 4)  TO WS-COMAR-YEAR.                   02157799
                                                                        02157899
       1570F-BLANQUEAR-CAMPOS-DAT. EXIT.                                02157999
                                                                        02158099
                                                                        02158199
      *---------------------------------------------------------------- 02158299
      * PROTEGER CAMPOS DE DATOS DE PANTALLA.                           02158399
      *---------------------------------------------------------------- 02158499
       1580I-PROTEGER-CAMPOS-DAT.                                       02158599
                                                                        02158699
           MOVE DFHPROTI TO NROCTAF                                     02158799
           MOVE DFHPROTI TO NUMCTAF                                     02158899
           MOVE DFHPROTI TO TDOCAUF                                     02158999
           MOVE DFHPROTI TO TDOCAUTF                                    02159099
           MOVE DFHPROTI TO NDOCAUF                                     02159199
           MOVE DFHPROTI TO NDOCAUTF                                    02159299
           MOVE DFHPROTI TO PORCOMF                                     02159399
           MOVE DFHPROTI TO PORCOMIF                                    02159499
           MOVE DFHPROTI TO DIAF                                        02159599
           MOVE DFHPROTI TO DAYF                                        02159699
           MOVE DFHPROTI TO MESF                                        02159799
           MOVE DFHPROTI TO MONTHF                                      02159899
           MOVE DFHPROTI TO ANIOF                                       02159999
           MOVE DFHPROTI TO YEARF.                                      02160099
                                                                        02160199
       1580F-PROTEGER-CAMPOS-DAT. EXIT.                                 02160299
                                                                        02160399
      *---------------------------------------------------------------- 02160499
      * VALIDAR CAMPOS CLAVES DE PANTALLA.                              02160599
      *---------------------------------------------------------------- 02160699
       2000I-VALIDAR-CAMPOS-CLAVES.                                     02161099
                                                                        02170075
           MOVE TIPDOCI OF MCSA554I TO WS-TIP-DOC                       02171499
                                                                        02171599
           IF (WS-TIP-DOC NOT = 'DU') AND                               02172099
              (WS-TIP-DOC NOT = 'PA') AND                               02173099
              (WS-TIP-DOC NOT = 'PE')                                   02174099
              MOVE 'TIPO DE DOCUMENTO INVALIDO!' TO                     02175099
                   MSSGO OF MCSA554O                                    02176099
              MOVE -1 TO TIPDOCL                                        02177099
              PERFORM 9500I-VISUALIZAR-MENSAJE                          02178099
                 THRU 9500F-VISUALIZAR-MENSAJE                          02179099
           END-IF                                                       02180099
                                                                        02220099
           IF NRODOCI OF MCSA554I NOT NUMERIC OR                        02230099
              NRODOCI OF MCSA554I = ZEROS                               02240099
              MOVE 'NUMERO DE DOCUMENTO INVALIDO!' TO                   02250099
                   MSSGO OF MCSA554O                                    02250199
              MOVE -1 TO NRODOCL                                        02250299
              PERFORM 9500I-VISUALIZAR-MENSAJE                          02250399
                 THRU 9500F-VISUALIZAR-MENSAJE                          02250499
           END-IF                                                       02250599
                                                                        02250699
           MOVE NUMBOXI OF MCSA554I TO CR-NRO-CAJA                      02250899
                                                                        02250999
           IF CR-NRO-CAJA IS NOT NUMERIC OR                             02251099
              CR-NRO-CAJA IS EQUAL SPACES                               02252099
              MOVE 'NUMERO CAJA INVALIDO!' TO                           02254099
                   MSSGO   OF MCSA554O                                  02255099
              MOVE -1 TO NUMBOXL                                        02256099
              PERFORM 9500I-VISUALIZAR-MENSAJE                          02259099
                 THRU 9500F-VISUALIZAR-MENSAJE                          02260099
           END-IF                                                       02271099
                                                                        02272099
           MOVE WS-COMAR-TIP-NRO-DOC TO WS-TIP-NRO-DOC-AUX              02290199
                                                                        02290299
           PERFORM 8000I-LEER-PERSONA                                   02296099
              THRU 8000F-LEER-PERSONA                                   02297099
                                                                        02297199
           EVALUATE WS-RESP                                             02298099
              WHEN DFHRESP(NORMAL)                                      02300099
                 CONTINUE                                               02310099
              WHEN DFHRESP(NOTFND)                                      02410099
                 PERFORM 1400I-DATE-TIME                                02450099
                    THRU 1400F-DATE-TIME                                02460099
                 MOVE 'CLIENTE INEXISTENTE' TO                          02480099
                      MSSGO OF MCSA554O                                 02481099
                 MOVE TIPDOCI OF MCSA554I TO WS-AUX-TIPDOC              02490099
                 MOVE NRODOCI OF MCSA554I TO WS-AUX-NRODOC              02500099
                 MOVE WS-AUX-TIPDOC TO TIPDOCO OF MCSA554O              02510099
                 MOVE WS-AUX-NRODOC TO NRODOCO OF MCSA554O              02520099
                 MOVE -1 TO TIPDOCL                                     02530099
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       02530299
                    THRU 9500F-VISUALIZAR-MENSAJE                       02530399
              WHEN OTHER                                                02550099
                 MOVE 'PROBLEMA CON ARCHIVO PERSONA' TO                 02560099
                      MSSGO OF MCSA554O                                 02561099
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       02570199
                    THRU 9500F-VISUALIZAR-MENSAJE                       02570299
           END-EVALUATE.                                                02580099
                                                                        02630097
           PERFORM 8100I-LEER-MAE-CAJA                                  02631099
              THRU 8100F-LEER-MAE-CAJA                                  02632099
                                                                        02633099
           EVALUATE WS-RESP                                             02713099
              WHEN DFHRESP(NORMAL)                                      02714099
                 IF CS-MARCA-ACTIVA NOT = 'L'                           02715099
                    MOVE 'CAJA NO DISPONIBLE' TO MSSGO OF MCSA554O      02716099
                    MOVE -1 TO NUMBOXL                                  02717099
                    PERFORM 9500I-VISUALIZAR-MENSAJE                    02719099
                       THRU 9500F-VISUALIZAR-MENSAJE                    02719199
                 END-IF                                                 02719299
              WHEN DFHRESP(NOTFND)                                      02719399
                 PERFORM 1400I-DATE-TIME                                02719599
                 THRU 1400F-DATE-TIME                                   02719699
                 MOVE 'CAJA INEXISTENTE'  TO  MSSGO OF MCSA554O         02719799
                 MOVE NUMBOXI OF MCSA554I TO WS-AUX-NUMBOX              02719899
                 MOVE WS-AUX-NUMBOX TO NUMBOXO OF MCSA554O              02719999
                 MOVE -1 TO NUMBOXL                                     02720099
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       02722099
                    THRU 9500F-VISUALIZAR-MENSAJE                       02723099
              WHEN OTHER                                                02724099
                 MOVE 'PROBLEMA CON ARCHIVO MAECAJA' TO                 02725099
                 MSSGO OF MCSA554O                                      02726099
                 MOVE -1 TO NUMBOXL                                     02727099
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       02729099
                    THRU 9500F-VISUALIZAR-MENSAJE                       02729199
           END-EVALUATE.                                                02729299
                                                                        02729399
           PERFORM 1500I-PROTEGER-CAMPOS-CLA                            02729799
              THRU 1500F-PROTEGER-CAMPOS-CLA                            02729899
           PERFORM 1560I-MOSTRAR-CAMPOS-DAT                             02729999
              THRU 1560F-MOSTRAR-CAMPOS-DAT                             02730099
                                                                        02730199
           MOVE 'INGRESE LOS DATOS Y PRESIONE ENTER' TO                 02730399
                MSSGO OF MCSA554O                                       02730499
           MOVE 2   TO WS-PASO-PANTALLA                                 02730599
           MOVE -1  TO NUMCTAL                                          02730699
           PERFORM 9500I-VISUALIZAR-MENSAJE                             02730799
              THRU 9500F-VISUALIZAR-MENSAJE.                            02730899
                                                                        02730999
       2000F-VALIDAR-CAMPOS-CLAVES. EXIT.                               02731099
                                                                        02732099
      *---------------------------------------------------------------- 02882099
      * VALIDAR CAMPOS DE DATOS DE PANTALLA.                            02883099
      *---------------------------------------------------------------- 02884099
       2100I-VALIDAR-CAMPOS-DAT.                                        02890099
                                                                        02900060
           MOVE NUMCTAI   OF MCSA554I TO WS-COMAR-NUMCTA                02911099
           MOVE TDOCAUTI  OF MCSA554I TO WS-COMAR-TDOCAUT               02912099
           MOVE NDOCAUTI  OF MCSA554I TO WS-COMAR-NDOCAUT               02913099
           MOVE PORCOMII  OF MCSA554I TO WS-COMAR-PORCOMI               02914099
           MOVE DAYI      OF MCSA554I TO WS-COMAR-DAY                   02915099
           MOVE MONTHI    OF MCSA554I TO WS-COMAR-MONTH                 02916099
           MOVE YEARI     OF MCSA554I TO WS-COMAR-YEAR                  02917099
                                                                        02920074
           MOVE NUMCTAI OF MCSA554I TO CR-NRO-CUENTA                    03460099
                                                                        03461099
           IF CR-NRO-CUENTA IS NOT NUMERIC                              03470099
              OR CR-NRO-CUENTA IS EQUAL ZEROS                           03480099
                                                                        03481099
              MOVE 'NUMERO CUENTA INVALIDO!' TO                         03490099
                   MSSGO   OF MCSA554O                                  03491099
              MOVE -1 TO NUMCTAL                                        03500099
              PERFORM 9500I-VISUALIZAR-MENSAJE                          03510199
                 THRU 9500F-VISUALIZAR-MENSAJE                          03510299
           END-IF                                                       03520074
                                                                        03530074
           IF TDOCAUTI = TIPDOCI OF MCSA554I AND                        03560099
              NDOCAUTI = NRODOCI OF MCSA554I                            03570099
              MOVE 'TITULAR NO PUEDE SER AUTORIZADO' TO                 03580099
                  MSSGO OF MCSA554O                                     03581099
              MOVE -1 TO TDOCAUTL                                       03590099
              PERFORM 9500I-VISUALIZAR-MENSAJE                          03600199
                 THRU 9500F-VISUALIZAR-MENSAJE                          03600299
           END-IF                                                       03610099
                                                                        03611099
           MOVE TDOCAUTI OF MCSA554I TO WS-TIP-DOCAUT                   03620099
                                                                        03621099
           IF (WS-TIP-DOCAUT NOT = 'DU') AND                            03623099
              (WS-TIP-DOCAUT NOT = 'PA') AND                            03624099
              (WS-TIP-DOCAUT NOT = 'PE')                                03625099
              MOVE 'TIPO DE DOCUMENTO AUTORIZADO INVALIDO!' TO          03640099
                   MSSGO OF MCSA554O                                    03641099
              MOVE -1 TO TDOCAUTL                                       03650099
              PERFORM 9500I-VISUALIZAR-MENSAJE                          03660199
                 THRU 9500F-VISUALIZAR-MENSAJE                          03661099
           END-IF                                                       03662099
                                                                        03671099
           IF NDOCAUTI OF MCSA554I NOT NUMERIC OR                       03690499
              NDOCAUTI OF MCSA554I = LOW-VALUES                         03690599
                                                                        03691099
              MOVE 'NUMERO DE DOCUMENTO AUTORIZADO INVALIDO!' TO        03700099
                   MSSGO OF MCSA554O                                    03701099
              MOVE -1 TO NDOCAUTL                                       03710099
              PERFORM 9500I-VISUALIZAR-MENSAJE                          03720199
                 THRU 9500F-VISUALIZAR-MENSAJE                          03721099
           END-IF                                                       03722099
                                                                        03731099
           MOVE TDOCAUTI OF MCSA554I TO WS-TIPDOC-AUX                   03740099
           MOVE NDOCAUTI OF MCSA554I TO WS-NRODOC-AUX                   03750099
                                                                        03750199
           IF (TDOCAUTI OF MCSA554I = SPACES) OR                        03750299
              (NDOCAUTI OF MCSA554I = SPACES)                           03750399
              NEXT SENTENCE                                             03750499
           ELSE                                                         03750699
              PERFORM 8000I-LEER-PERSONA                                03752099
                 THRU 8000F-LEER-PERSONA                                03753099
                                                                        03841099
              EVALUATE WS-RESP                                          03850099
                 WHEN DFHRESP(NORMAL)                                   03860099
                    CONTINUE                                            03870099
                 WHEN DFHRESP(NOTFND)                                   03890099
                    MOVE 'AUTORIZADO NO ES CLIENTE' TO                  03910099
                         MSSGO OF MCSA554O                              03911099
                    MOVE TDOCAUTI OF MCSA554I TO                        03920099
                         WS-AUX-TIPDOC                                  03921099
                    MOVE NDOCAUTI OF MCSA554I TO                        03930099
                         WS-AUX-NRODOC                                  03931099
                    MOVE WS-AUX-TIPDOC TO                               03940099
                         TDOCAUTO OF MCSA554O                           03941099
                    MOVE WS-AUX-NRODOC TO                               03950099
                         NDOCAUTO OF MCSA554O                           03951099
                    MOVE -1 TO TDOCAUTL                                 03960099
                    PERFORM 9500I-VISUALIZAR-MENSAJE                    03991099
                       THRU 9500F-VISUALIZAR-MENSAJE                    03992099
                 WHEN OTHER                                             04020099
                    MOVE 'PROBLEMA CON ARCHIVO PERSONA' TO              04030099
                         MSSGO OF MCSA554O                              04031099
                    PERFORM 9500I-VISUALIZAR-MENSAJE                    04042099
                       THRU 9500F-VISUALIZAR-MENSAJE                    04043099
              END-EVALUATE                                              04060099
           END-IF                                                       04090079
                                                                        04100074
           MOVE PORCOMII TO CR-PORC-BONIF-COMI                          04120099
                                                                        04121099
           IF CR-PORC-BONIF-COMI IS NOT NUMERIC OR                      04130074
              CR-PORC-BONIF-COMI IS EQUAL ZEROS                         04140074
                                                                        04141099
              MOVE 'BONIFICACION INVALIDA' TO                           04150099
                   MSSGO OF MCSA554O                                    04151099
              MOVE -1 TO PORCOMIL                                       04160099
              PERFORM 9500I-VISUALIZAR-MENSAJE                          04171099
                 THRU 9500F-VISUALIZAR-MENSAJE                          04180099
           END-IF                                                       04181099
                                                                        04182099
           IF CR-PORC-BONIF-COMI > 0 AND CR-PORC-BONIF-COMI <= 100      04190099
              CONTINUE                                                  04200099
           ELSE                                                         04210099
              MOVE 'BONIFICACION INVALIDA' TO                           04220099
                   MSSGO OF MCSA554O                                    04221099
              MOVE -1 TO PORCOMIL                                       04230099
              PERFORM 9500I-VISUALIZAR-MENSAJE                          04240199
                 THRU 9500F-VISUALIZAR-MENSAJE                          04241099
           END-IF                                                       04260074
                                                                        04270074
      *    VALIDACION FECHA ALTA *                                      04280099
           MOVE DAYI   OF MCSA554I TO WS-DIA-A-VAL.                     04290099
           MOVE MONTHI OF MCSA554I TO WS-MES-A-VAL.                     04300099
           MOVE YEARI  OF MCSA554I TO WS-ANIO-A-VAL.                    04310099
                                                                        04311099
           PERFORM 7000I-VALIDAR-FECHA                                  04320099
              THRU 7000F-VALIDAR-FECHA                                  04321099
                                                                        04640060
           MOVE 3   TO WS-PASO-PANTALLA                                 04641099
           PERFORM 1580I-PROTEGER-CAMPOS-DAT                            04641199
              THRU 1580F-PROTEGER-CAMPOS-DAT                            04641299
           MOVE DFHPROTN TO TECPF5F                                     04641399
           MOVE 'PRESIONE PF10 PARA CONFIRMAR' TO                       04641599
                MSSGO OF MCSA554O                                       04641699
           PERFORM 9500I-VISUALIZAR-MENSAJE                             04641799
              THRU 9500F-VISUALIZAR-MENSAJE.                            04641899
                                                                        04710060
       2100F-VALIDAR-CAMPOS-DAT. EXIT.                                  04720099
                                                                        04740060
      *---------------------------------------------------------------- 04741099
      * PROCESO DE ALTA.                                                04742099
      *---------------------------------------------------------------- 04743099
       3000I-PROCESO-ALTA.                                              04750099
                                                                        04751099
           MOVE SPACES TO CR-RELA.                                      04760099
           MOVE TIPDOCI  OF MCSA554I  TO WS-COMAR-TIPDOC                04770099
           MOVE NRODOCI  OF MCSA554I  TO WS-COMAR-NRODOC                04780099
           MOVE NUMBOXI  OF MCSA554I  TO WS-COMAR-CAJA.                 04791099
                                                                        04792099
           MOVE TIPDOCI  OF MCSA554I  TO CR-TIP-DOC.                    04800099
           MOVE NRODOCI  OF MCSA554I  TO CR-NRO-DOC.                    04810099
           MOVE TDOCAUTI OF MCSA554I  TO CR-AUT-TDOC.                   04820099
           MOVE NDOCAUTI OF MCSA554I  TO CR-AUT-NDOC.                   04830099
           MOVE WS-COMAR-CAJA         TO CR-NRO-CAJA.                   04841099
           MOVE NUMCTAI  OF MCSA554I  TO CR-NRO-CUENTA.                 04850099
           MOVE PORCOMII OF MCSA554I  TO CR-PORC-BONIF-COMI             04850199
           MOVE DAYI     OF MCSA554I  TO WS-DIAALT                      04850299
           MOVE MONTHI   OF MCSA554I  TO WS-MESALT                      04850499
           MOVE YEARI    OF MCSA554I  TO WS-ANIALT                      04850599
           MOVE WS-AUX-FECHA          TO CR-FECHA-ALTA.                 04850699
                                                                        04851099
           PERFORM 8200I-WRI-MAE-REL                                    04852099
              THRU 8200F-WRI-MAE-REL.                                   04853099
                                                                        04941099
           EVALUATE WS-RESP                                             04942099
              WHEN DFHRESP(NORMAL)                                      04950099
                 PERFORM 1400I-DATE-TIME                                04980099
                    THRU 1400F-DATE-TIME                                04981099
                 PERFORM 3100I-OCUPAR-CAJA                              05000099
                    THRU 3100F-OCUPAR-CAJA                              05010099
              WHEN  DFHRESP(DUPREC)                                     05030099
                 MOVE 'RELACION EXISTENTE' TO                           05040099
                      MSSGO OF MCSA554O                                 05040299
                 PERFORM 9950I-VOLVER-CON-ERROR                         05040399
                    THRU 9950F-VOLVER-CON-ERROR                         05040499
              WHEN OTHER                                                05050099
                 MOVE 'ALTA ERRONEA' TO                                 05080099
                      MSSGO OF MCSA554O                                 05080199
                 PERFORM 9950I-VOLVER-CON-ERROR                         05080299
                    THRU 9950F-VOLVER-CON-ERROR                         05080399
           END-EVALUATE.                                                05100099
                                                                        05110074
       3000F-PROCESO-ALTA. EXIT.                                        05130099
                                                                        05131099
      *---------------------------------------------------------------- 05141099
      * PROCESO DE OCUPACION DE UNA CAJA DE SEGURIDAD.                  05142099
      *---------------------------------------------------------------- 05143099
       3100I-OCUPAR-CAJA.                                               05150099
                                                                        05160085
           PERFORM 8120I-LEER-CAJA-UPD                                  05161099
              THRU 8120F-LEER-CAJA-UPD                                  05162099
                                                                        05163099
           EVALUATE WS-RESP                                             05270090
              WHEN DFHRESP(NORMAL)                                      05280099
                 MOVE 'O' TO CS-MARCA-ACTIVA                            05290099
                                                                        05291099
                 PERFORM 8300I-REW-MAE-CAJA                             05292099
                    THRU 8300F-REW-MAE-CAJA                             05293099
                                                                        05294099
                 IF WS-RESP = DFHRESP(NORMAL)                           05370099
      ***************************************************               05370199
      *  OJO ES PARA PROBAR PARA NO ARRUINAR LOS DATOS                  05370299
      *  UNA VEZ HECHO CAMBIAR EL ROLLBACK POR COMMIT                   05370399
      *--------------------------------------------------               05370499
                    PERFORM 9100I-PROCESO-COMMIT                        05371099
                       THRU 9100F-PROCESO-COMMIT                        05372099
      *             PERFORM 9120I-PROCESO-ROLLBACK                      05372199
      *                THRU 9120F-PROCESO-ROLLBACK                      05372299
      ***************************************************               05372399
                    MOVE 'ALTA Y UPDATE CAJA EXITOSOS' TO               05380099
                         MSSGO OF MCSA554O                              05380199
                    MOVE -1      TO TIPDOCL                             05380799
                    MOVE 1       TO WS-PASO-PANTALLA                    05380899
                    MOVE DFHDFHI TO TECPF5F                             05380999
                    PERFORM 1530I-BLANQUEAR-CAMPOS-CLA                  05381099
                       THRU 1530F-BLANQUEAR-CAMPOS-CLA                  05381199
                    PERFORM 1570I-BLANQUEAR-CAMPOS-DAT                  05381299
                       THRU 1570F-BLANQUEAR-CAMPOS-DAT                  05381399
                    PERFORM 1520I-DESPROTEGER-CAMPOS-CLA                05381499
                       THRU 1520F-DESPROTEGER-CAMPOS-CLA                05381599
                    PERFORM 1210I-COMAR-A-PAN-CLA                       05381699
                       THRU 1210F-COMAR-A-PAN-CLA                       05381799
                    PERFORM 1230I-COMAR-A-PAN-DAT                       05381899
                       THRU 1230F-COMAR-A-PAN-DAT                       05381999
                    PERFORM 1540I-OCULTAR-CAMPOS-DAT                    05382099
                       THRU 1540F-OCULTAR-CAMPOS-DAT                    05382199
                    PERFORM 9500I-VISUALIZAR-MENSAJE                    05382299
                       THRU 9500F-VISUALIZAR-MENSAJE                    05383099
                 ELSE                                                   05390099
                    MOVE 'ERROR UPDATE DE CAJA' TO MSSGO OF MCSA554O    05400099
                    PERFORM 9120I-PROCESO-ROLLBACK                      05400199
                       THRU 9120F-PROCESO-ROLLBACK                      05400299
                    PERFORM 9950I-VOLVER-CON-ERROR                      05401099
                       THRU 9950F-VOLVER-CON-ERROR                      05401199
                 END-IF                                                 05410099
                                                                        05420085
              WHEN OTHER                                                05430099
                 MOVE 'ERROR ARCHIVO MAECAJA' TO MSSGO OF MCSA554O      05440099
                 PERFORM 9950I-VOLVER-CON-ERROR                         05440199
                    THRU 9950F-VOLVER-CON-ERROR                         05440299
           END-EVALUATE.                                                05460085
                                                                        05480085
       3100F-OCUPAR-CAJA. EXIT.                                         05490099
                                                                        05490199
      *---------------------------------------------------------------- 05490299
      * VALIDAR FECHA.                                                  05490399
      *---------------------------------------------------------------- 05490499
       7000I-VALIDAR-FECHA.                                             05490599
                                                                        05490699
           IF WS-DIA-A-VAL IS NOT NUMERIC  OR                           05490799
              WS-MES-A-VAL IS NOT NUMERIC  OR                           05490899
              WS-ANIO-A-VAL IS NOT NUMERIC                              05490999
              MOVE 'FECHA INVALIDA' TO MSSGO OF MCSA554O                05491099
                                                                        05491199
              MOVE -1 TO DAYL                                           05491299
                                                                        05491399
              PERFORM 9500I-VISUALIZAR-MENSAJE                          05491499
                                                                        05491599
                 THRU 9500F-VISUALIZAR-MENSAJE                          05491699
           END-IF.                                                      05491799
                                                                        05492099
           IF WS-MES-A-VAL > 00 AND                                     05493099
              WS-MES-A-VAL <= 12                                        05494099
              IF WS-DIA-A-VAL > 00 AND                                  05495099
                 WS-DIA-A-VAL <= 31                                     05496099
                 PERFORM 7020I-CALC-VALIDEZ-FECHA                       05497099
                    THRU 7020F-CALC-VALIDEZ-FECHA                       05498099
              ELSE                                                      05499099
                 MOVE 'FECHA INVALIDA' TO                               05500099
                      MSSGO OF MCSA554O                                 05510099
                                                                        05520099
                 MOVE -1 TO DAYL                                        05530099
                                                                        05540099
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       05550099
                                                                        05560099
                    THRU 9500F-VISUALIZAR-MENSAJE                       05570099
              END-IF                                                    05580099
           ELSE                                                         05590099
              MOVE 'FECHA INVALIDA' TO                                  05600099
                   MSSGO OF MCSA554O                                    05610099
              MOVE -1 TO DAYL                                           05620099
              PERFORM 9500I-VISUALIZAR-MENSAJE                          05630099
                 THRU 9500F-VISUALIZAR-MENSAJE                          05640099
           END-IF.                                                      05650099
                                                                        05651099
       7000F-VALIDAR-FECHA. EXIT.                                       05660099
                                                                        05680099
      *---------------------------------------------------------------- 05681099
      * CALCULAR LA VALIDEZ DE LA FECHA.                                05682099
      *---------------------------------------------------------------- 05683099
       7020I-CALC-VALIDEZ-FECHA.                                        05690099
                                                                        05691099
           IF WS-MES-A-VAL = 02                                         05700099
              IF WS-DIA-A-VAL > 29                                      05710099
                 MOVE 'FECHA INVALIDA' TO                               05720099
                      MSSGO OF MCSA554O                                 05730099
                                                                        05740099
                 MOVE -1 TO DAYL                                        05750099
                                                                        05760099
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       05770099
                                                                        05771099
                    THRU 9500F-VISUALIZAR-MENSAJE                       05772099
              END-IF                                                    05773099
                                                                        05774099
              IF WS-DIA-A-VAL = 29                                      05775099
                 DIVIDE WS-ANIO-A-VAL-N BY 4                            05775199
                        GIVING WS-ANIO-A-VAL-RESU                       05775299
                        REMAINDER WS-RESTO-VAL-4                        05775399
                 DIVIDE WS-ANIO-A-VAL-N BY 100                          05775499
                        GIVING WS-ANIO-A-VAL-RESU                       05775599
                        REMAINDER WS-RESTO-VAL-100                      05775699
                 DIVIDE WS-ANIO-A-VAL-N BY 400                          05775799
                        GIVING WS-ANIO-A-VAL-RESU                       05775899
                        REMAINDER WS-RESTO-VAL-400                      05775999
                 IF WS-RESTO-VAL-4 = 0                                  05776099
                    IF WS-RESTO-VAL-100 = 0                             05777099
                       IF WS-RESTO-VAL-400 = 0                          05778099
                          CONTINUE                                      05779099
                       ELSE                                             05779199
                          MOVE 'FECHA INVALIDA' TO                      05779299
                               MSSGO OF MCSA554O                        05779399
                                                                        05779499
                          MOVE -1 TO DAYL                               05779599
                                                                        05779699
                          PERFORM 9500I-VISUALIZAR-MENSAJE              05779799
                                                                        05779899
                             THRU 9500F-VISUALIZAR-MENSAJE              05779999
                       END-IF                                           05780099
                    END-IF                                              05780199
                 ELSE                                                   05780299
                    MOVE 'FECHA INVALIDA' TO                            05780399
                         MSSGO OF MCSA554O                              05780499
                                                                        05780599
                    MOVE -1 TO DAYL                                     05780699
                                                                        05780799
                    PERFORM 9500I-VISUALIZAR-MENSAJE                    05780899
                                                                        05780999
                       THRU 9500F-VISUALIZAR-MENSAJE                    05781099
                 END-IF                                                 05781199
              END-IF                                                    05781299
           ELSE                                                         05781399
              IF WS-MES-A-VAL = 04 OR                                   05781499
                 WS-MES-A-VAL = 06 OR                                   05781599
                 WS-MES-A-VAL = 09 OR                                   05781699
                 WS-MES-A-VAL = 11                                      05781799
                 IF WS-DIA-A-VAL > 30                                   05781899
                    MOVE 'FECHA INVALIDA' TO                            05781999
                         MSSGO OF MCSA554O                              05782099
                                                                        05782199
                    MOVE -1 TO DAYL                                     05782299
                                                                        05782399
                    PERFORM 9500I-VISUALIZAR-MENSAJE                    05782499
                      THRU 9500F-VISUALIZAR-MENSAJE                     05782699
                 END-IF                                                 05782799
              END-IF                                                    05782899
           END-IF.                                                      05782999
                                                                        05783099
       7020F-CALC-VALIDEZ-FECHA. EXIT.                                  05783199
                                                                        05783299
      *---------------------------------------------------------------- 05784099
      * LEER MAESTRO DE PERSONAS.                                       05790099
      *---------------------------------------------------------------- 05800099
       8000I-LEER-PERSONA.                                              05810099
                                                                        05820099
           EXEC CICS  READ                                              05830099
              DATASET (WS-DATASET-PERSO)                                05840099
              RIDFLD  (WS-TIP-NRO-DOC-AUX)                              05850099
              INTO    (REG-PERSONA)                                     05860099
              LENGTH  (WS-DATASET-PERSO-LEN)                            05870099
              EQUAL                                                     05880099
              RESP    (WS-RESP)                                         05890099
              RESP2   (WS-RESP2)                                        05900099
           END-EXEC.                                                    05910099
                                                                        05920099
       8000F-LEER-PERSONA. EXIT.                                        05930099
                                                                        05940099
      *---------------------------------------------------------------- 05950099
      * LEER MAESTRO DE CAJAS DE SEGURIDAD.                             05960099
      *---------------------------------------------------------------- 05970099
       8100I-LEER-MAE-CAJA.                                             05970199
                                                                        05970299
           EXEC CICS  READ                                              05970399
              DATASET (WS-DATASET-CAJA)                                 05970499
              RIDFLD  (WS-COMAR-CAJA)                                   05970599
              INTO    (CS-CAJA)                                         05970699
              LENGTH  (WS-DATASET-CAJA-LEN)                             05970799
              EQUAL                                                     05970899
              RESP    (WS-RESP)                                         05970999
              RESP2   (WS-RESP2)                                        05971099
           END-EXEC.                                                    05971199
                                                                        05971399
       8100F-LEER-MAE-CAJA. EXIT.                                       05971499
                                                                        05971599
      *---------------------------------------------------------------- 05971699
      * LEER PARA ACTUALIZAR EL MAESTRO DE CAJAS DE SEGURIDAD.          05971799
      *---------------------------------------------------------------- 05971899
       8120I-LEER-CAJA-UPD.                                             05971999
                                                                        05972099
           EXEC CICS  READ                                              05972199
              DATASET (WS-DATASET-CAJA)                                 05972299
              RIDFLD  (WS-COMAR-CAJA)                                   05972399
              INTO    (CS-CAJA)                                         05972499
              LENGTH  (WS-DATASET-CAJA-LEN)                             05972599
              EQUAL                                                     05972699
              UPDATE                                                    05972799
              RESP    (WS-RESP)                                         05972899
              RESP2   (WS-RESP2)                                        05972999
           END-EXEC.                                                    05973099
                                                                        05973299
       8120F-LEER-CAJA-UPD. EXIT.                                       05973399
                                                                        05973499
      *---------------------------------------------------------------- 05973599
      * GRABAR MAESTRO DE RELACIONES.                                   05973699
      *---------------------------------------------------------------- 05973799
       8200I-WRI-MAE-REL.                                               05973899
                                                                        05973999
           EXEC CICS    WRITE                                           05974099
              FILE      (WS-DATASET-RELA)                               05974199
              FROM      (CR-RELA)                                       05974299
              RIDFLD    (WS-COMMAREA-AUX)                               05974399
              LENGTH    (WS-DATASET-RELA-LEN)                           05974499
              KEYLENGTH (WS-DATASET-RELA-KEY-LEN)                       05974599
              RESP      (WS-RESP)                                       05974699
              RESP2     (WS-RESP2)                                      05974799
           END-EXEC.                                                    05974899
                                                                        05974999
       8200F-WRI-MAE-REL. EXIT.                                         05975099
                                                                        05975199
      *---------------------------------------------------------------- 05975299
      * ACTUALIZAR MAESTRO DE CAJAS DE SEGURIDAD.                       05975399
      *---------------------------------------------------------------- 05975499
       8300I-REW-MAE-CAJA.                                              05975599
                                                                        05975699
           EXEC CICS REWRITE                                            05975799
              FILE   (WS-DATASET-CAJA)                                  05975899
              FROM   (CS-CAJA)                                          05975999
              LENGTH (WS-DATASET-CAJA-LEN)                              05976099
              RESP   (WS-RESP)                                          05976199
              RESP2  (WS-RESP2)                                         05976299
           END-EXEC.                                                    05976399
                                                                        05976499
       8300F-REW-MAE-CAJA. EXIT.                                        05976599
                                                                        05976699
      *---------------------------------------------------------------- 05976799
      * PROCESO PARA UTILIZAR EL MODO PRE-CONVERSACIONAL.               05976899
      *---------------------------------------------------------------- 05977099
       9000I-RETURN-TRANSID.                                            05980099
                                                                        05990099
           MOVE LENGTH OF WS-COMMAREA TO WS-COMAR-LONG.                 05991099
                                                                        05992099
           EXEC CICS                                                    06000099
              RETURN                                                    06010099
              TRANSID  ('S554')                                         06020099
              COMMAREA (WS-COMMAREA)                                    06030099
              LENGTH(WS-COMAR-LONG)                                     06031099
           END-EXEC.                                                    06040099
                                                                        06050022
       9000F-RETURN-TRANSID. EXIT.                                      06060099
                                                                        06070099
      *---------------------------------------------------------------- 06071099
      * PROCESO COMMIT.                                                 06072099
      *---------------------------------------------------------------- 06073099
       9100I-PROCESO-COMMIT.                                            06073199
                                                                        06073299
           EXEC CICS                                                    06073399
              SYNCPOINT                                                 06073499
           END-EXEC.                                                    06073599
                                                                        06074199
       9100F-PROCESO-COMMIT. EXIT.                                      06074299
                                                                        06074399
      *---------------------------------------------------------------- 06074499
      * PROCESO ROLLBACK.                                               06074599
      *---------------------------------------------------------------- 06074699
       9120I-PROCESO-ROLLBACK.                                          06074799
                                                                        06074899
           EXEC CICS SYNCPOINT                                          06074999
               ROLLBACK                                                 06075099
           END-EXEC.                                                    06075199
                                                                        06075399
       9120F-PROCESO-ROLLBACK. EXIT.                                    06075499
                                                                        06075599
      *---------------------------------------------------------------- 06075699
      * VISUALIZAR MENSAJE EN PANTALLA.                                 06075799
      *---------------------------------------------------------------- 06076099
       9500I-VISUALIZAR-MENSAJE.                                        06110099
                                                                        06120099
           PERFORM 1400I-DATE-TIME                                      06121099
              THRU 1400F-DATE-TIME                                      06122099
                                                                        06122199
           MOVE LENGTH OF MCSA554O  TO WS-SEND-MAP-LONG                 06122299
                                                                        06123099
           PERFORM 1300I-SEND-MAP                                       06124099
              THRU 1300F-SEND-MAP                                       06125099
                                                                        06126099
           PERFORM 9000I-RETURN-TRANSID                                 06127099
              THRU 9000F-RETURN-TRANSID.                                06128099
                                                                        06220199
       9500F-VISUALIZAR-MENSAJE. EXIT.                                  06240099
                                                                        06250099
      *---------------------------------------------------------------- 06250199
      * VISUALIZAR MENSAJE DE ERROR.                                    06250299
      *---------------------------------------------------------------- 06250399
       9900I-VISUALIZAR-ERROR.                                          06254099
                                                                        06255099
           EXEC CICS                                                    06256099
              SEND CONTROL ERASE                                        06257099
           END-EXEC.                                                    06258099
                                                                        06259099
           MOVE WS-MAP-MSG TO MSSGO                                     06259199
                                                                        06259299
           EXEC CICS                                                    06259399
              SEND TEXT                                                 06259499
              FROM (WS-MAP-MSG)                                         06259599
           END-EXEC.                                                    06259699
                                                                        06259799
       9900F-VISUALIZAR-ERROR. EXIT.                                    06259899
                                                                        06259999
      *---------------------------------------------------------------- 06260099
      * PROCESO PARA VOLVER CON ERROR AL GRABAR, ACTUALIZAR, ETC.       06260199
      *---------------------------------------------------------------- 06260299
       9950I-VOLVER-CON-ERROR.                                          06260399
                                                                        06260499
           MOVE -1 TO NUMCTAL                                           06260599
           MOVE 2  TO WS-PASO-PANTALLA                                  06260699
           MOVE DFHDFHI TO TECPF5F                                      06260799
                                                                        06260899
           PERFORM 1210I-COMAR-A-PAN-CLA                                06260999
              THRU 1210F-COMAR-A-PAN-CLA                                06261099
                                                                        06261199
           PERFORM 1500I-PROTEGER-CAMPOS-CLA                            06261299
              THRU 1500F-PROTEGER-CAMPOS-CLA                            06261399
                                                                        06261499
           PERFORM 1560I-MOSTRAR-CAMPOS-DAT                             06261599
              THRU 1560F-MOSTRAR-CAMPOS-DAT                             06261699
                                                                        06263199
           PERFORM 9500I-VISUALIZAR-MENSAJE                             06263299
              THRU 9500F-VISUALIZAR-MENSAJE.                            06263399
                                                                        06263499
       9950F-VOLVER-CON-ERROR. EXIT.                                    06263599
                                                                        06263699
      *---------------------------------------------------------------- 06264099
      * PROCESO PARA VOLVER CON PF12.                                   06270099
      *---------------------------------------------------------------- 06280099
       9999I-VOLVER.                                                    06290099
                                                                        06300099
           EXEC CICS                                                    06310099
              SEND CONTROL ERASE                                        06320099
           END-EXEC                                                     06330099
                                                                        06340099
           EXEC CICS XCTL                                               06350099
              PROGRAM ('PCSAXT54')                                      06360099
           END-EXEC.                                                    06370099
                                                                        06380099
       9999F-VOLVER. EXIT.                                              06390099
                                                                        06400099

