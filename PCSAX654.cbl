       IDENTIFICATION DIVISION.                                         00010022
       PROGRAM-ID PCSAX654.                                             00020099
      ******************************************************************00021099
      * SISTEMA..: CAJAS DE SEGURIAD                                   *00022099
      * TRANSACC.: S654                                                *00023099
      * VERSION..: 01                                         FEB 2025 *00024099
      * ANALISTAS: MARIO DEANDREIS / JUAN ALMEIDA.                     *00025099
      *                                                                *00026099
      * OBJETIVO.: MENU MENU ABMC RELACION CLIENTE/CAJA.               *00028099
      *            OPCION PF3 BAJA RELACION CLIENTE/CAJA.              *00029099
      *                                                                *00029199
      ******************************************************************00029299
       DATA DIVISION.                                                   00030022
       FILE SECTION.                                                    00040022
       WORKING-STORAGE SECTION.                                         00050022
                                                                        00060022
       01 WS-DATASET.                                                   00070099
          03 WS-DATASET-RELA           PIC X(08)  VALUE 'RELACCS'.      00400099
          03 WS-DATASET-RELA-LEN       PIC S9(04) COMP VALUE 80.        00410099
          03 WS-DATASET-RELA-KEY-LEN   PIC S9(04) COMP VALUE 16.        00420099
          03 WS-DATASET-CAJA           PIC X(08)  VALUE 'MAECAJA'.      00440099
          03 WS-DATASET-CAJA-LEN       PIC S9(04) COMP VALUE 80.        00450099
          03 WS-DATASET-CAJA-KEY-LEN   PIC S9(04) COMP VALUE 03.        00460099
          03 WS-DATASET-BAJREL         PIC X(08)  VALUE 'BAJRELA'.      00480099
          03 WS-DATASET-BAJREL-LEN     PIC S9(04) COMP VALUE 80.        00490099
          03 WS-DATASET-BAJREL-KEY-LEN PIC S9(04) COMP VALUE 24.        00500099
                                                                        00510099
       01 WS-VARIABLES.                                                 00520022
          03 WS-MAP-01                 PIC X(07)  VALUE 'MCSA654'.      00550099
          03 WS-MAPSET-01              PIC X(07)  VALUE 'MCSA654'.      00560099
          03 WS-SEND-MAP-LONG          PIC S9(04) COMP.                 00570099
          03 WS-COMAR-LONG             PIC S9(04) COMP.                 00571099
          03 WS-ABSTIME                PIC S9(16) COMP VALUE +0.        00580099
          03 WS-FECHA                  PIC X(10)  VALUE SPACES.         00590099
          03 WS-SEP-DATE               PIC X      VALUE '/'.            00600099
          03 WS-HORA                   PIC X(08)  VALUE SPACES.         00610099
          03 WS-SEP-HOUR               PIC X      VALUE ':'.            00620099
          03 WS-RESP                   PIC S9(04) COMP.                 00630099
          03 WS-RESP2                  PIC S9(04) COMP.                 00640099
          03 WS-CONFIRMAR              PIC X VALUE 'Y'.                 00650099
          03 WS-NORMAL                 PIC X VALUE '*'.                 00660099
          03 WS-ENTER                  PIC X VALUE ' '.                 00670099
          03 WS-PASO                   PIC 99 VALUE ZEROS.              00680099
          03 WS-MAP-MSG                PIC X(72).                       00690099
          03 WS-LOW-VALUE              PIC X(60).                       00691099
                                                                        00700079
       01 WS-FECHA-AAAAMMDD.                                            00710099
          03 WS-AAAAMMDD-ANIO          PIC 9(04) VALUE ZEROS.           00720099
          03 WS-AAAAMMDD-MES           PIC 9(02) VALUE ZEROS.           00730099
          03 WS-AAAAMMDD-DIA           PIC 9(02) VALUE ZEROS.           00740099
                                                                        00750033
       01 WS-FECHA-W.                                                   00760073
          03 WS-DIA-W                  PIC 9(02) VALUE ZEROS.           00770099
          03 WS-SEP-W                  PIC 9(01) VALUE ZEROS.           00780099
          03 WS-MES-W                  PIC 9(02) VALUE ZEROS.           00790099
          03 WS-SEP-W                  PIC 9(01) VALUE ZEROS.           00800099
          03 WS-ANIO-W                 PIC 9(04) VALUE ZEROS.           00810099
                                                                        00820099
       01 WS-FECHA-WR.                                                  00830099
          03 WS-ANIO-WR                PIC 9(04) VALUE ZEROS.           00840099
          03 WS-MES-WR                 PIC 9(02) VALUE ZEROS.           00850099
          03 WS-DIA-WR                 PIC 9(02) VALUE ZEROS.           00860099
                                                                        00861099
       01 WS-COMMAREA.                                                  01020099
          03 WS-COMMAREA-AUX.                                           01030099
             05 WS-COMAR-TIPDOC        PIC X(02).                       01050099
             05 WS-COMAR-NRODOC        PIC 9(11).                       01060099
             05 WS-COMAR-CAJA          PIC 9(03).                       01070099
          03 WS-COMAR-DATOS.                                            01080099
             05 WS-COMAR-NUMCTA        PIC 9(05).                       01090099
             05 WS-COMAR-TDOCAUT       PIC X(02).                       01091099
             05 WS-COMAR-NDOCAUT       PIC 9(11).                       01092099
             05 WS-COMAR-PORCOMI       PIC 9(03).                       01093099
             05 WS-COMAR-DAY           PIC 9(02).                       01094099
             05 WS-COMAR-MONTH         PIC 9(02).                       01095099
             05 WS-COMAR-YEAR          PIC 9(04).                       01096099
             05 WS-COMAR-FECBAJ        PIC 9(08).                       01096199
          03 WS-PASO-PANTALLA          PIC 9(01).                       01097099
                                                                        01098099
       COPY MCSA654.                                                    01100099
       COPY DFHBMSCA.                                                   01110027
       COPY DFHAID.                                                     01120022
       COPY CSRELAC.                                                    01130075
       COPY CSCAJA.                                                     01140080
       COPY CSBAJREL.                                                   01150080
                                                                        01160022
       LINKAGE SECTION.                                                 01170022
                                                                        01180022
         01 DFHCOMMAREA PIC X(70).                                      01190099
                                                                        01200022
      *---------------------------------------------------------------- 01201099
      *                                                                 01202099
      *---------------------------------------------------------------- 01203099
       PROCEDURE DIVISION USING DFHCOMMAREA.                            01210054
       MAIN-PROGRAM.                                                    01220022
                                                                        01230022
           MOVE DFHCOMMAREA TO WS-COMMAREA.                             01280299
           MOVE LOW-VALUE   TO WS-LOW-VALUE.                            01280399
           MOVE LENGTH OF MCSA654O TO WS-SEND-MAP-LONG.                 01280499
                                                                        01280599
           IF EIBCALEN = 0                                              01281099
              PERFORM 1000I-INICIALIZAR-MAP                             01282099
                 THRU 1000F-INICIALIZAR-MAP                             01283099
           END-IF.                                                      01284099
                                                                        01285099
           PERFORM 1100I-RECEIVE-MAP                                    01286099
              THRU 1100F-RECEIVE-MAP.                                   01287099
                                                                        01288099
           EVALUATE WS-PASO-PANTALLA                                    01289399
              WHEN  2                                                   01290199
                 PERFORM 1210I-COMAR-A-PAN-CLA                          01290299
                    THRU 1210F-COMAR-A-PAN-CLA                          01290399
                 PERFORM 1230I-COMAR-A-PAN-DAT                          01290499
                    THRU 1230F-COMAR-A-PAN-DAT                          01290599
                 PERFORM 1240I-EVAL-TECLA-CONF                          01290699
                    THRU 1240F-EVAL-TECLA-CONF                          01290799
              WHEN OTHER                                                01290899
                 PERFORM 1190I-INICIALIZAR-PANT1                        01291199
                    THRU 1190F-INICIALIZAR-PANT1                        01291299
                 PERFORM 1200I-EVAL-TECLA-PART1                         01291399
                    THRU 1200F-EVAL-TECLA-PART1                         01291499
           END-EVALUATE.                                                01291599
                                                                        01291699
       MAIN-PROGRAM-FINAL. EXIT.                                        01291799
                                                                        01291899
      *---------------------------------------------------------------- 01291999
      * INICIALIZAR EL MAPA DE LA PANTALLA.                             01292099
      *---------------------------------------------------------------- 01292199
       1000I-INICIALIZAR-MAP.                                           01292299
                                                                        01292399
           MOVE LOW-VALUES TO WS-COMMAREA                               01292599
           MOVE LOW-VALUE  TO MCSA654O                                  01292699
           MOVE LOW-VALUE  TO MCSA654I                                  01292799
           MOVE -1         TO TIPDOCL                                   01292899
           MOVE 1          TO WS-PASO-PANTALLA                          01292999
                                                                        01293099
           PERFORM 1400I-DATE-TIME                                      01293199
              THRU 1400F-DATE-TIME                                      01293299
                                                                        01293399
           MOVE 'INGRESE LOS DATOS Y PRESIONE ENTER' TO                 01293499
                MSSGO OF MCSA654O                                       01293599
                                                                        01293699
           PERFORM 1190I-INICIALIZAR-PANT1                              01293799
              THRU 1190F-INICIALIZAR-PANT1                              01293899
                                                                        01293999
           PERFORM 1300I-SEND-MAP                                       01294099
              THRU 1300F-SEND-MAP                                       01294199
                                                                        01294299
           IF WS-RESP = DFHRESP(NORMAL)                                 01294399
              PERFORM 9000I-RETURN-TRANSID                              01294499
                 THRU 9000F-RETURN-TRANSID                              01294599
           ELSE                                                         01294699
              MOVE 'TRANS. S654 FINALIZADA C/ERROR' TO WS-MAP-MSG       01294799
              PERFORM 9900I-VISUALIZAR-ERROR                            01294899
                 THRU 9900F-VISUALIZAR-ERROR                            01294999
           END-IF.                                                      01295099
                                                                        01295199
       1000F-INICIALIZAR-MAP. EXIT.                                     01295299
                                                                        01295399
      *---------------------------------------------------------------- 01295499
      * RECIBIR EL MAPA DESDE LA PANTALLA.                              01295599
      *---------------------------------------------------------------- 01295699
       1100I-RECEIVE-MAP.                                               01295799
                                                                        01295899
           EXEC CICS RECEIVE                                            01295999
              MAP    (WS-MAP-01)                                        01296099
              MAPSET (WS-MAPSET-01)                                     01296199
              INTO   (MCSA654I)                                         01296299
              RESP   (WS-RESP)                                          01296399
           END-EXEC.                                                    01296499
                                                                        01296599
       1100F-RECEIVE-MAP. EXIT.                                         01296699
                                                                        01296799
      *---------------------------------------------------------------- 01296899
      * INICIALIZAR LOS CAMPOS CLAVES Y DE INGRESO DE DATOS.            01296999
      *---------------------------------------------------------------- 01297099
       1190I-INICIALIZAR-PANT1.                                         01297199
                                                                        01297299
           PERFORM 1520I-DESPROTEGER-CAMPOS-CLA                         01297399
              THRU 1520F-DESPROTEGER-CAMPOS-CLA.                        01297499
                                                                        01297599
           PERFORM 1540I-OCULTAR-CAMPOS-DAT                             01297699
              THRU 1540F-OCULTAR-CAMPOS-DAT.                            01297799
                                                                        01297899
       1190F-INICIALIZAR-PANT1. EXIT.                                   01297999
                                                                        01298099
      *---------------------------------------------------------------- 01298199
      * EVALUAR TECLA EN EL INGRESO DE LOS CAMPOS CLAVES DE LA PARTE 1. 01298299
      *---------------------------------------------------------------- 01298399
       1200I-EVAL-TECLA-PART1.                                          01298499
                                                                        01298599
           MOVE DFHDFHI TO TECPF5F.                                     01298699
                                                                        01298799
           EVALUATE EIBAID                                              01298899
                                                                        01298999
              WHEN DFHENTER                                             01299099
                 PERFORM 1510I-PAN-A-COMAR-CLA                          01299199
                    THRU 1510F-PAN-A-COMAR-CLA                          01299299
                 PERFORM 2000I-VALIDAR-CAMPOS-CLAVES                    01299399
                    THRU 2000F-VALIDAR-CAMPOS-CLAVES                    01299499
                                                                        01299599
              WHEN DFHPF5                                               01299699
                 PERFORM 1530I-BLANQUEAR-CAMPOS-CLA                     01299799
                    THRU 1530F-BLANQUEAR-CAMPOS-CLA                     01299899
                 PERFORM 1190I-INICIALIZAR-PANT1                        01299999
                    THRU 1190F-INICIALIZAR-PANT1                        01300099
                 PERFORM 1210I-COMAR-A-PAN-CLA                          01300199
                    THRU 1210F-COMAR-A-PAN-CLA                          01300299
                 MOVE -1 TO TIPDOCL                                     01300399
                 MOVE 1  TO WS-PASO-PANTALLA                            01300499
                 MOVE 'INGRESE LOS DATOS Y PRESIONE ENTER' TO           01300599
                      MSSGO OF MCSA654O                                 01300699
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       01300799
                    THRU 9500F-VISUALIZAR-MENSAJE                       01300899
                                                                        01300999
              WHEN DFHPF12                                              01301099
                 PERFORM 9999I-VOLVER THRU 9999F-VOLVER                 01301199
                                                                        01301299
              WHEN OTHER                                                01301399
                 PERFORM 1510I-PAN-A-COMAR-CLA                          01301499
                    THRU 1510F-PAN-A-COMAR-CLA                          01301599
                 MOVE -1 TO TIPDOCL                                     01301699
                 MOVE 1  TO WS-PASO-PANTALLA                            01301799
                 PERFORM 1190I-INICIALIZAR-PANT1                        01301899
                    THRU 1190F-INICIALIZAR-PANT1                        01301999
                 MOVE 'TECLA PRESIONADA INVALIDA!' TO                   01302099
                      MSSGO  OF MCSA654O                                01302199
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       01302299
                    THRU 9500F-VISUALIZAR-MENSAJE                       01302399
           END-EVALUATE.                                                01302499
                                                                        01302599
       1200F-EVAL-TECLA-PART1. EXIT.                                    01302699
                                                                        01303099
      *---------------------------------------------------------------- 01305199
      * RESPALDAR LOS CAMPOS CLAVES DESDE LA COMMAREA EN LOS DE INPUT.  01305299
      *---------------------------------------------------------------- 01305399
       1210I-COMAR-A-PAN-CLA.                                           01305499
                                                                        01305599
           MOVE WS-COMAR-TIPDOC TO TIPDOCI  OF MCSA654I                 01305699
                                   TIPDOCO  OF MCSA654O                 01305799
           MOVE WS-COMAR-NRODOC TO NRODOCI  OF MCSA654I                 01305899
                                   NRODOCO  OF MCSA654O                 01305999
           MOVE WS-COMAR-CAJA   TO NUMBOXI  OF MCSA654I                 01306099
                                   NUMBOXO  OF MCSA654O.                01306199
                                                                        01306299
       1210F-COMAR-A-PAN-CLA. EXIT.                                     01306399
                                                                        01306499
      *---------------------------------------------------------------- 01306599
      * RESPALDAR LOS CAMPOS DE DATOS DESDE LA COMMAREA EN LOS DE INPUT 01306699
      *---------------------------------------------------------------- 01306799
       1230I-COMAR-A-PAN-DAT.                                           01306899
                                                                        01306999
           MOVE WS-COMAR-NUMCTA  TO NUMCTAI  OF MCSA654I                01307099
                                    NUMCTAO  OF MCSA654O                01307199
           MOVE WS-COMAR-TDOCAUT TO TDOCAUTI OF MCSA654I                01307299
                                    TDOCAUTO OF MCSA654O                01307399
           MOVE WS-COMAR-NDOCAUT TO NDOCAUTI OF MCSA654I                01307499
                                    NDOCAUTO OF MCSA654O                01307599
           MOVE WS-COMAR-PORCOMI TO PORCOMII OF MCSA654I                01307699
                                    PORCOMIO OF MCSA654O                01307799
           MOVE WS-COMAR-DAY     TO DAYI     OF MCSA654I                01307899
                                    DAYO     OF MCSA654O                01307999
           MOVE WS-COMAR-MONTH   TO MONTHI   OF MCSA654I                01308099
                                    MONTHO   OF MCSA654O                01308199
           MOVE WS-COMAR-YEAR    TO YEARI    OF MCSA654I                01308299
                                    YEARO    OF MCSA654O.               01308399
                                                                        01308499
       1230F-COMAR-A-PAN-DAT. EXIT.                                     01308599
                                                                        01308699
      *---------------------------------------------------------------- 01308799
      * EVALUAR TECLA EN LA CONFIRMACION DE DATOS PARA LA PARTE DE CONF 01308899
      *---------------------------------------------------------------- 01308999
       1240I-EVAL-TECLA-CONF.                                           01309099
                                                                        01309199
           MOVE DFHPROTN TO TECPF5F                                     01309299
                                                                        01309399
           EVALUATE EIBAID                                              01309499
                                                                        01309599
              WHEN DFHPF10                                              01309699
                 PERFORM 1510I-PAN-A-COMAR-CLA                          01309799
                    THRU 1510F-PAN-A-COMAR-CLA                          01309899
                 PERFORM 1550I-PAN-A-COMAR-DAT                          01309999
                    THRU 1550F-PAN-A-COMAR-DAT                          01310099
                                                                        01310199
      *          PERFORM 8100I-PURGAR-CAMPO                             01310299
      *             THRU 8100F-PURGASAVEMPO                             01310399
                 PERFORM 3000I-PROCESO-BAJA                             01310499
                    THRU 3000F-PROCESO-BAJA                             01310599
                                                                        01310699
              WHEN DFHPF12                                              01310799
                 MOVE -1 TO TIPDOCL                                     01310899
                 MOVE 1  TO WS-PASO-PANTALLA                            01310999
                 MOVE DFHDFHI TO TECPF5F                                01311099
                 PERFORM 1210I-COMAR-A-PAN-CLA                          01311199
                    THRU 1210F-COMAR-A-PAN-CLA                          01311299
                 PERFORM 1540I-OCULTAR-CAMPOS-DAT                       01311399
                    THRU 1540F-OCULTAR-CAMPOS-DAT                       01311499
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       01311599
                    THRU 9500F-VISUALIZAR-MENSAJE                       01311699
                                                                        01311799
              WHEN OTHER                                                01311899
                 MOVE DFHPROTN TO TECPF5F                               01311999
                 PERFORM 1210I-COMAR-A-PAN-CLA                          01312099
                    THRU 1210F-COMAR-A-PAN-CLA                          01312199
                 PERFORM 1230I-COMAR-A-PAN-DAT                          01312299
                    THRU 1230F-COMAR-A-PAN-DAT                          01312399
                 PERFORM 1500I-PROTEGER-CAMPOS-CLA                      01312499
                    THRU 1500F-PROTEGER-CAMPOS-CLA                      01312599
                 MOVE 2  TO WS-PASO-PANTALLA                            01312699
                 MOVE 'TECLA PRESIONADA INVALIDA!' TO                   01312799
                      MSSGO  OF MCSA654O                                01312899
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       01312999
                    THRU 9500F-VISUALIZAR-MENSAJE                       01313099
           END-EVALUATE.                                                01313199
                                                                        01313299
       1240F-EVAL-TECLA-CONF. EXIT.                                     01313399
                                                                        01313499
      *---------------------------------------------------------------- 01313599
      * ENVIAR EL MAPA A LA PANTALLA.                                   01313699
      *---------------------------------------------------------------- 01313799
       1300I-SEND-MAP.                                                  01313899
                                                                        01313999
           EXEC CICS SEND                                               01314099
              MAP    (WS-MAP-01)                                        01314199
              MAPSET (WS-MAPSET-01)                                     01314299
              FROM   (MCSA654O)                                         01314399
              LENGTH (WS-SEND-MAP-LONG)                                 01314499
              ERASE                                                     01314599
              FREEKB                                                    01314699
              RESP   (WS-RESP)                                          01314799
              CURSOR                                                    01314899
           END-EXEC.                                                    01314999
                                                                        01315099
       1300F-SEND-MAP. EXIT.                                            01315199
                                                                        01315299
      *---------------------------------------------------------------- 01315399
      * RECUPERAR FECHA Y HORA DEL SISTEMA.                             01315499
      *---------------------------------------------------------------- 01315599
       1400I-DATE-TIME.                                                 01315699
                                                                        01315799
           EXEC CICS  ASKTIME                                           01315899
              ABSTIME (WS-ABSTIME)                                      01315999
           END-EXEC.                                                    01316099
                                                                        01316199
           EXEC CICS   FORMATTIME                                       01316299
              ABSTIME  (WS-ABSTIME)                                     01316399
              DDMMYYYY (WS-FECHA) DATESEP(WS-SEP-DATE)                  01316499
              TIME     (WS-HORA) TIMESEP(WS-SEP-HOUR)                   01316599
           END-EXEC.                                                    01316699
                                                                        01316799
           MOVE WS-FECHA TO SYSDATEO OF MCSA654O.                       01316899
           MOVE WS-HORA  TO SYSTIMEO OF MCSA654O.                       01316999
                                                                        01317099
       1400F-DATE-TIME. EXIT.                                           01320099
                                                                        01940022
      *---------------------------------------------------------------- 01940199
      * PROTEGER CAMPOS DE PANTALLA QUE FORMAN LA CLAVE.                01940299
      *---------------------------------------------------------------- 01940399
       1500I-PROTEGER-CAMPOS-CLA.                                       01940499
                                                                        01940599
           MOVE DFHPROTI TO TIPDOCF                                     01940699
           MOVE DFHPROTI TO NRODOCF                                     01940799
           MOVE DFHPROTI TO NUMBOXF.                                    01940899
                                                                        01940999
       1500F-PROTEGER-CAMPOS-CLA. EXIT.                                 01941099
                                                                        01941199
      *---------------------------------------------------------------- 01941299
      * RESTARURAR LOS CAMPOS CLAVES DESDE LOS DE INPUT A LA COMMAREA.  01941399
      *---------------------------------------------------------------- 01941499
       1510I-PAN-A-COMAR-CLA.                                           01941599
                                                                        01941699
           MOVE TIPDOCI OF MCSA654I TO WS-COMAR-TIPDOC                  01941799
           MOVE NRODOCI OF MCSA654I TO WS-COMAR-NRODOC                  01941899
           MOVE NUMBOXI OF MCSA654I TO WS-COMAR-CAJA.                   01941999
                                                                        01942099
       1510F-PAN-A-COMAR-CLA. EXIT.                                     01942199
                                                                        01942299
      *---------------------------------------------------------------- 01942399
      * DEPROTEGER CAMPOS DE PANTALLA QUE FORMAN LA CLAVE.              01942499
      *---------------------------------------------------------------- 01942599
       1520I-DESPROTEGER-CAMPOS-CLA.                                    01942699
                                                                        01942799
           MOVE DFHDFHI TO TIPDOCF                                      01942899
           MOVE DFHDFHI TO NRODOCF                                      01942999
           MOVE DFHDFHI TO NUMBOXF.                                     01943099
                                                                        01943199
       1520F-DESPROTEGER-CAMPOS-CLA. EXIT.                              01943299
                                                                        01943399
      *---------------------------------------------------------------- 01943499
      * BLANQUEAR CAMPOS DE DATOS DE PANTALLA.                          01943599
      *---------------------------------------------------------------- 01943699
       1530I-BLANQUEAR-CAMPOS-CLA.                                      01943799
                                                                        01943899
           MOVE WS-LOW-VALUE(1: 2)  TO WS-COMAR-TIPDOC                  01943999
           MOVE WS-LOW-VALUE(1: 11) TO WS-COMAR-NRODOC                  01944099
           MOVE WS-LOW-VALUE(1: 3)  TO WS-COMAR-CAJA.                   01944199
                                                                        01944299
       1530F-BLANQUEAR-CAMPOS-CLA. EXIT.                                01944399
                                                                        01944499
      *---------------------------------------------------------------- 01944599
      * OCULTAR CAMPOS DE DATOS DE PANTALLA.                            01944699
      *---------------------------------------------------------------- 01944799
       1540I-OCULTAR-CAMPOS-DAT.                                        01944899
                                                                        01944999
           MOVE DFHPROTN TO CONTRAF                                     01945099
           MOVE DFHPROTN TO NROCTAF                                     01945199
           MOVE DFHPROTN TO NUMCTAF                                     01945299
           MOVE DFHPROTN TO TDOCAUF                                     01945399
           MOVE DFHPROTN TO TDOCAUTF                                    01945499
           MOVE DFHPROTN TO NDOCAUF                                     01945599
           MOVE DFHPROTN TO NDOCAUTF                                    01945699
           MOVE DFHPROTN TO PORCOMF                                     01945799
           MOVE DFHPROTN TO PORCOMIF                                    01945899
           MOVE DFHPROTN TO DIAF                                        01945999
           MOVE DFHPROTN TO DAYF                                        01946099
           MOVE DFHPROTN TO MESF                                        01946199
           MOVE DFHPROTN TO MONTHF                                      01946299
           MOVE DFHPROTN TO ANIOF                                       01946399
           MOVE DFHPROTN TO YEARF.                                      01946499
                                                                        01946599
       1540F-OCULTAR-CAMPOS-DAT. EXIT.                                  01946699
                                                                        01946799
      *---------------------------------------------------------------- 01946899
      * RESTARURAR LOS CAMPOS DE DATOS DESDE LOS DE INPUT A LA COMMAREA 01946999
      *---------------------------------------------------------------- 01947099
       1550I-PAN-A-COMAR-DAT.                                           01947199
                                                                        01947299
           MOVE NUMCTAI  OF MCSA654I TO WS-COMAR-NUMCTA                 01947399
           MOVE TDOCAUTI OF MCSA654I TO WS-COMAR-TDOCAUT                01947499
           MOVE NDOCAUTI OF MCSA654I TO WS-COMAR-NDOCAUT                01947599
           MOVE PORCOMII OF MCSA654I TO WS-COMAR-PORCOMI                01947699
           MOVE DAYI     OF MCSA654I TO WS-COMAR-DAY                    01947799
           MOVE MONTHI   OF MCSA654I TO WS-COMAR-MONTH                  01947899
           MOVE YEARI    OF MCSA654I TO WS-COMAR-YEAR.                  01947999
                                                                        01948099
       1550F-PAN-A-COMAR-DAT. EXIT.                                     01948199
                                                                        01948399
      *---------------------------------------------------------------- 01948499
      * VISUALIZAR CAMPOS DE DATOS DE PANTALLA.                         01948599
      *---------------------------------------------------------------- 01948699
       1560I-MOSTRAR-CAMPOS-DAT.                                        01948799
                                                                        01948899
           MOVE DFHDFHI TO CONTRAF                                      01948999
           MOVE DFHDFHI TO NROCTAF                                      01949099
           MOVE DFHDFHI TO NUMCTAF                                      01949199
           MOVE DFHDFHI TO TDOCAUF                                      01949299
           MOVE DFHDFHI TO TDOCAUTF                                     01949399
           MOVE DFHDFHI TO NDOCAUF                                      01949499
           MOVE DFHDFHI TO NDOCAUTF                                     01949599
           MOVE DFHDFHI TO PORCOMF                                      01949699
           MOVE DFHDFHI TO PORCOMIF                                     01949799
           MOVE DFHDFHI TO DIAF                                         01949899
           MOVE DFHDFHI TO DAYF                                         01949999
           MOVE DFHDFHI TO MESF                                         01950099
           MOVE DFHDFHI TO MONTHF                                       01950199
           MOVE DFHDFHI TO ANIOF                                        01950299
           MOVE DFHDFHI TO YEARF.                                       01950399
                                                                        01950499
       1560F-MOSTRAR-CAMPOS-DAT. EXIT.                                  01950599
                                                                        01950699
      *---------------------------------------------------------------- 01950799
      * BLANQUEAR CAMPOS DE DATOS DE PANTALLA.                          01950899
      *---------------------------------------------------------------- 01950999
       1570I-BLANQUEAR-CAMPOS-DAT.                                      01951099
                                                                        01951199
           MOVE WS-LOW-VALUE(1: 5)  TO WS-COMAR-NUMCTA                  01951299
           MOVE WS-LOW-VALUE(1: 2)  TO WS-COMAR-TDOCAUT                 01951399
           MOVE WS-LOW-VALUE(1: 11) TO WS-COMAR-NDOCAUT                 01951499
           MOVE WS-LOW-VALUE(1: 3)  TO WS-COMAR-PORCOMI                 01951599
           MOVE WS-LOW-VALUE(1: 2)  TO WS-COMAR-DAY                     01951699
           MOVE WS-LOW-VALUE(1: 2)  TO WS-COMAR-MONTH                   01951799
           MOVE WS-LOW-VALUE(1: 4)  TO WS-COMAR-YEAR.                   01951899
                                                                        01951999
       1570F-BLANQUEAR-CAMPOS-DAT. EXIT.                                01952099
                                                                        01952199
      *---------------------------------------------------------------- 01952299
      * VALIDAR CAMPOS CLAVES DE PANTALLA.                              01952399
      *---------------------------------------------------------------- 01952499
       2000I-VALIDAR-CAMPOS-CLAVES.                                     01952599
                                                                        01952699
           IF (TIPDOCI OF MCSA654I NOT = 'DU') AND                      01953599
              (TIPDOCI OF MCSA654I NOT = 'PA') AND                      01953699
              (TIPDOCI OF MCSA654I NOT = 'PE')                          01953799
              MOVE 'TIPO DE DOCUMENTO INVALIDO!' TO                     01953899
                   MSSGO OF MCSA654O                                    01953999
              MOVE -1 TO TIPDOCL                                        01954199
              PERFORM 9500I-VISUALIZAR-MENSAJE                          01954299
                 THRU 9500F-VISUALIZAR-MENSAJE                          01954399
           END-IF                                                       01954499
                                                                        01954599
           IF NRODOCI OF MCSA654I NOT NUMERIC OR                        01954699
              NRODOCI OF MCSA654I = ZEROS                               01954799
              MOVE 'NUMERO DE DOCUMENTO INVALIDO!' TO                   01954899
                   MSSGO OF MCSA654O                                    01954999
              MOVE -1 TO NRODOCL                                        01955199
              PERFORM 9500I-VISUALIZAR-MENSAJE                          01955299
                 THRU 9500F-VISUALIZAR-MENSAJE                          01955399
           END-IF                                                       01955499
                                                                        01955599
           IF NUMBOXI OF MCSA654I IS NOT NUMERIC OR                     01955699
              NUMBOXI OF MCSA654I IS EQUAL SPACES                       01955799
              MOVE 'NUMERO CAJA INVALIDO!' TO                           01955899
                   MSSGO   OF MCSA654O                                  01955999
              MOVE -1 TO NUMBOXL                                        01956199
              PERFORM 9500I-VISUALIZAR-MENSAJE                          01956299
                 THRU 9500F-VISUALIZAR-MENSAJE                          01956399
           END-IF                                                       01956499
                                                                        01956599
           PERFORM 1570I-BLANQUEAR-CAMPOS-DAT                           01956699
              THRU 1570F-BLANQUEAR-CAMPOS-DAT                           01956799
                                                                        01956899
           MOVE TIPDOCI OF MCSA654I TO CR-TIP-DOC                       01956999
           MOVE NRODOCI OF MCSA654I TO CR-NRO-DOC                       01957099
           MOVE NUMBOXI OF MCSA654I TO CR-NRO-CAJA                      01957199
                                                                        01957299
           PERFORM 8000I-LEER-RELACION                                  01957399
              THRU 8000F-LEER-RELACION                                  01957499
                                                                        01957599
           EVALUATE WS-RESP                                             01957699
              WHEN DFHRESP(NORMAL)                                      01957799
                 MOVE LENGTH OF MCSA654O TO WS-SEND-MAP-LONG            01957899
                                                                        01957999
                 MOVE CR-NRO-CUENTA      TO NUMCTAI  OF MCSA654I        01958099
                 MOVE CR-AUT-TDOC        TO TDOCAUTI OF MCSA654I        01958199
                 MOVE CR-AUT-NDOC        TO NDOCAUTI OF MCSA654I        01958299
                 MOVE CR-PORC-BONIF-COMI TO PORCOMII OF MCSA654I        01958399
                 MOVE CR-FECHA-ALTA      TO WS-FECHA-AAAAMMDD           01958499
                 MOVE WS-AAAAMMDD-ANIO   TO YEARI    OF MCSA654I        01958599
                 MOVE WS-AAAAMMDD-MES    TO MONTHI   OF MCSA654I        01958699
                 MOVE WS-AAAAMMDD-DIA    TO DAYI     OF MCSA654I        01958799
                                                                        01958899
                 PERFORM 1550I-PAN-A-COMAR-DAT                          01958999
                    THRU 1550F-PAN-A-COMAR-DAT                          01959099
                                                                        01959199
                 PERFORM 1560I-MOSTRAR-CAMPOS-DAT                       01959299
                    THRU 1560F-MOSTRAR-CAMPOS-DAT                       01959399
                                                                        01959499
                 PERFORM 1500I-PROTEGER-CAMPOS-CLA                      01959599
                    THRU 1500F-PROTEGER-CAMPOS-CLA                      01959699
                                                                        01959799
                 MOVE 'PRESIONE PF10 PARA CONFIRMAR' TO                 01959899
                      MSSGO OF MCSA654O                                 01959999
                                                                        01960099
                 MOVE 2 TO WS-PASO-PANTALLA                             01960199
                                                                        01960299
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       01960399
                    THRU 9500F-VISUALIZAR-MENSAJE                       01960499
                                                                        01960599
              WHEN DFHRESP(NOTFND)                                      01960699
                 MOVE 'RELACION INEXISTENTE' TO                         01960799
                      MSSGO OF MCSA654O                                 01960899
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       01960999
                    THRU 9500F-VISUALIZAR-MENSAJE                       01961099
                                                                        01961199
              WHEN OTHER                                                01961299
                 MOVE 'PROBLEMA CON ARCHIVO RELACCS' TO                 01961399
                      MSSGO OF MCSA654O                                 01961499
                 PERFORM 9500I-VISUALIZAR-MENSAJE                       01961599
                    THRU 9500F-VISUALIZAR-MENSAJE                       01961699
                                                                        01961799
           END-EVALUATE.                                                01961899
                                                                        01961999
       2000F-VALIDAR-CAMPOS-CLAVES. EXIT.                               01962099
                                                                        01970099
      *---------------------------------------------------------------- 03161099
      * PROCESO DE BAJA.                                                03162099
      *---------------------------------------------------------------- 03163099
       3000I-PROCESO-BAJA.                                              03170099
                                                                        03180072
           PERFORM 8200I-DEL-RELAC                                      03281099
              THRU 8200F-DEL-RELAC                                      03282099
                                                                        03283099
           IF WS-RESP = DFHRESP (NORMAL)                                03340060
              PERFORM 3100I-UPDATE-CAJA                                 03390099
                 THRU 3100F-UPDATE-CAJA                                 03400099
           ELSE                                                         03450060
              MOVE 'BAJA DE RELACION ERRONEA!' TO MSSGO OF MCSA654O     03460099
              PERFORM 9950I-VOLVER-CON-ERROR                            03460199
                 THRU 9950F-VOLVER-CON-ERROR                            03460299
           END-IF.                                                      03470099
                                                                        03480072
       3000F-PROCESO-BAJA. EXIT.                                        03610099
                                                                        03620072
      *---------------------------------------------------------------- 03631099
      * PROCESO DE ACTUALIZACION.                                       03632099
      *---------------------------------------------------------------- 03633099
       3100I-UPDATE-CAJA.                                               03640099
                                                                        03650079
      * DESOCUPAR CAJA *                                                03660079
                                                                        03660199
           PERFORM 8300I-LEER-CAJA-UP                                   03661099
              THRU 8300F-LEER-CAJA-UP                                   03662099
                                                                        03663099
           EVALUATE WS-RESP                                             03770079
              WHEN DFHRESP(NORMAL)                                      03780099
                                                                        03781099
                 MOVE 'L' TO CS-MARCA-ACTIVA                            03790099
                 PERFORM 8400I-REW-CAJA                                 03791099
                    THRU 8400F-REW-CAJA                                 03792099
                                                                        03793099
                 IF WS-RESP = DFHRESP(NORMAL)                           03870099
                    PERFORM 3200I-WRITE                                 03871099
                       THRU 3200F-WRITE                                 03872099
                 ELSE                                                   03890099
                    MOVE 'ERROR UPDATE DE CAJA' TO MSSGO OF MCSA654O    03900099
                    PERFORM 9120I-PROCESO-ROLLBACK                      03900199
                       THRU 9120F-PROCESO-ROLLBACK                      03900299
                    PERFORM 9950I-VOLVER-CON-ERROR                      03901099
                       THRU 9950F-VOLVER-CON-ERROR                      03902099
                 END-IF                                                 03910099
                                                                        03920079
              WHEN OTHER                                                03930099
                 MOVE 'ERROR DE LECTURA ARCHIVO DE CAJA' TO             03940099
                      MSSGO OF MCSA654O                                 03941099
                 PERFORM 9120I-PROCESO-ROLLBACK                         03941199
                    THRU 9120F-PROCESO-ROLLBACK                         03941299
                 PERFORM 9950I-VOLVER-CON-ERROR                         03942099
                    THRU 9950F-VOLVER-CON-ERROR                         03943099
                                                                        03950079
           END-EVALUATE.                                                03960079
                                                                        03970079
       3100F-UPDATE-CAJA. EXIT.                                         03990099
                                                                        04010099
      *---------------------------------------------------------------- 04011099
      * PROCESO DE GRABACION DEL ARCHIVO DE BAJA DE RELACION.           04012099
      *---------------------------------------------------------------- 04013099
       3200I-WRITE.                                                     04020099
                                                                        04021099
           MOVE SPACES TO CB-RELA.                                      04030099
           MOVE WS-COMAR-TIPDOC   TO CB-TIP-DOC                         04031099
           MOVE WS-COMAR-NRODOC   TO CB-NRO-DOC                         04033099
           MOVE WS-COMAR-CAJA     TO CB-NRO-CAJA                        04035099
                                                                        04035199
           PERFORM 1400I-DATE-TIME                                      04036099
              THRU 1400F-DATE-TIME                                      04036199
                                                                        04036299
           MOVE WS-FECHA(1: 2)    TO WS-AAAAMMDD-DIA                    04036399
           MOVE WS-FECHA(3: 2)    TO WS-AAAAMMDD-MES                    04036499
           MOVE WS-FECHA(7: 4)    TO WS-AAAAMMDD-ANIO                   04036599
           MOVE WS-FECHA-AAAAMMDD TO CB-FECHA-BAJA                      04036699
                                                                        04037099
           MOVE WS-COMAR-NUMCTA   TO CB-NRO-CTA                         04040099
           MOVE WS-COMAR-TDOCAUT  TO CB-AUT-TDOC                        04060099
           MOVE WS-COMAR-NDOCAUT  TO CB-AUT-NDOC                        04062099
           MOVE WS-COMAR-PORCOMI  TO CB-PORC-BONIF-COMI                 04064099
           MOVE WS-COMAR-DAY      TO WS-AAAAMMDD-DIA                    04066099
           MOVE WS-COMAR-MONTH    TO WS-AAAAMMDD-MES                    04068099
           MOVE WS-COMAR-YEAR     TO WS-AAAAMMDD-ANIO                   04069199
           MOVE WS-FECHA-AAAAMMDD TO CB-FECHA-ALTA                      04069399
                                                                        04070099
           PERFORM 8500I-WRI-BAJ-REL                                    04249299
              THRU 8500F-WRI-BAJ-REL                                    04249399
                                                                        04330199
           EVALUATE WS-RESP                                             04330299
               WHEN DFHRESP (NORMAL)                                    04330399
                  MOVE 'BAJA EXITOSA' TO MSSGO OF MCSA654O              04360099
      ***************************************************               04361099
      *  OJO ES PARA PROBAR PARA NO ARRUINAR LOS DATOS                  04362099
      *  UNA VEZ HECHO CAMBIAR EL ROLLBACK POR COMMIT                   04363099
      *--------------------------------------------------               04364099
                  PERFORM 9100I-PROCESO-COMMIT                          04365099
                     THRU 9100F-PROCESO-COMMIT                          04366099
      *           PERFORM 9120I-PROCESO-ROLLBACK                        04367099
      *              THRU 9120F-PROCESO-ROLLBACK                        04368099
      ***************************************************               04369099
                  MOVE -1      TO TIPDOCL                               04369199
                  MOVE 1       TO WS-PASO-PANTALLA                      04369299
                  MOVE DFHDFHI TO TECPF5F                               04369399
                  PERFORM 1530I-BLANQUEAR-CAMPOS-CLA                    04369499
                     THRU 1530F-BLANQUEAR-CAMPOS-CLA                    04369599
                  PERFORM 1570I-BLANQUEAR-CAMPOS-DAT                    04369699
                     THRU 1570F-BLANQUEAR-CAMPOS-DAT                    04369799
                  PERFORM 1520I-DESPROTEGER-CAMPOS-CLA                  04369899
                     THRU 1520F-DESPROTEGER-CAMPOS-CLA                  04369999
                  PERFORM 1210I-COMAR-A-PAN-CLA                         04370099
                     THRU 1210F-COMAR-A-PAN-CLA                         04370199
                  PERFORM 1230I-COMAR-A-PAN-DAT                         04370299
                     THRU 1230F-COMAR-A-PAN-DAT                         04370399
                  PERFORM 1540I-OCULTAR-CAMPOS-DAT                      04370499
                     THRU 1540F-OCULTAR-CAMPOS-DAT                      04370599
                  PERFORM 9500I-VISUALIZAR-MENSAJE                      04370799
                     THRU 9500F-VISUALIZAR-MENSAJE                      04371099
               WHEN DFHRESP (DUPREC)                                    04380099
                  MOVE 'CLAVE DUPLICADA WRITE BAJA' TO                  04390099
                       MSSGO OF MCSA654O                                04390199
                  PERFORM 9120I-PROCESO-ROLLBACK                        04391099
                     THRU 9120F-PROCESO-ROLLBACK                        04392099
                  PERFORM 9950I-VOLVER-CON-ERROR                        04393099
                     THRU 9950F-VOLVER-CON-ERROR                        04394099
               WHEN OTHER                                               04400099
                  MOVE 'ERROR WRITE BAJA' TO MSSGO OF MCSA654O          04410099
                  PERFORM 9120I-PROCESO-ROLLBACK                        04420099
                     THRU 9120F-PROCESO-ROLLBACK                        04430099
                  PERFORM 9950I-VOLVER-CON-ERROR                        04431099
                     THRU 9950F-VOLVER-CON-ERROR                        04432099
           END-EVALUATE.                                                04450099
                                                                        04460099
       3200F-WRITE. EXIT.                                               04470099
                                                                        04480099
      *---------------------------------------------------------------- 04770099
      * LEER ARCHIVO DE RELACIONES.                                     04780099
      *---------------------------------------------------------------- 04790099
       8000I-LEER-RELACION.                                             04800099
                                                                        04810099
           EXEC CICS  READ                                              04820099
              DATASET (WS-DATASET-RELA)                                 04830099
              RIDFLD  (WS-COMMAREA-AUX)                                 04840099
              INTO    (CR-RELA)                                         04850099
              LENGTH  (WS-DATASET-RELA-LEN)                             04860099
              EQUAL                                                     04870099
              RESP    (WS-RESP)                                         04890099
              RESP2   (WS-RESP2)                                        04891099
           END-EXEC.                                                    04900099
                                                                        04910099
       8000F-LEER-RELACION. EXIT.                                       04920099
                                                                        04930099
      *---------------------------------------------------------------- 04940099
      * ELIMINAR CARACTERES ESPECIALES Y ALFA EN CAMPO NUMERICO.        04950099
      *---------------------------------------------------------------- 04960099
       8100I-PURGAR-CAMPO.                                              04970099
                                                                        04980099
           EXEC CICS BIF DEEDIT                                         04981099
              FIELD(WS-PASO)                                            04982099
              LENGTH(2)                                                 04983099
           END-EXEC.                                                    04984099
                                                                        04985099
       8100F-PURGAR-CAMPO. EXIT.                                        05090099
                                                                        05100099
      *---------------------------------------------------------------- 05110099
      * BORRAR UN REGISTRO EN LA TABLA DE RELACIONES.                   05120099
      *---------------------------------------------------------------- 05130099
       8200I-DEL-RELAC.                                                 05140099
                                                                        05150099
           EXEC CICS DELETE                                             05151099
              FILE   (WS-DATASET-RELA)                                  05152099
              RIDFLD (WS-COMMAREA-AUX)                                  05153099
              RESP   (WS-RESP)                                          05154099
              RESP2  (WS-RESP2)                                         05154199
           END-EXEC.                                                    05155099
                                                                        05250099
       8200F-DEL-RELAC. EXIT.                                           05260099
                                                                        05270099
      *---------------------------------------------------------------- 05270199
      * LEER MAESTRO DE CAJAS DE SEGURIDAD.                             05270299
      *---------------------------------------------------------------- 05270399
       8300I-LEER-CAJA-UP.                                              05270499
                                                                        05270599
           EXEC CICS  READ                                              05270699
              DATASET (WS-DATASET-CAJA)                                 05270799
              RIDFLD  (WS-COMAR-CAJA)                                   05270899
              INTO    (CS-CAJA)                                         05270999
              LENGTH  (WS-DATASET-CAJA-LEN)                             05271099
              EQUAL                                                     05271199
              UPDATE                                                    05271299
              RESP    (WS-RESP)                                         05271399
              RESP2   (WS-RESP2)                                        05271499
           END-EXEC.                                                    05271599
                                                                        05271699
       8300F-LEER-CAJA-UP. EXIT.                                        05272799
                                                                        05272899
      *---------------------------------------------------------------- 05272999
      * ACTUALIZAR MAESTRO DE CAJAS DE SEGURIDAD.                       05273099
      *---------------------------------------------------------------- 05273199
       8400I-REW-CAJA.                                                  05273299
                                                                        05273399
           EXEC CICS REWRITE                                            05273499
              FILE   (WS-DATASET-CAJA)                                  05273599
              FROM   (CS-CAJA)                                          05273699
              LENGTH (WS-DATASET-CAJA-LEN)                              05273799
              RESP   (WS-RESP)                                          05273899
              RESP2  (WS-RESP2)                                         05273999
           END-EXEC.                                                    05274099
                                                                        05274899
       8400F-REW-CAJA. EXIT.                                            05274999
                                                                        05275099
      *---------------------------------------------------------------- 05275199
      * GRABAR ARCHIVO DE BAJA DE RELACIONES.                           05275299
      *---------------------------------------------------------------- 05275399
       8500I-WRI-BAJ-REL.                                               05275499
                                                                        05275599
           EXEC CICS WRITE                                              05275699
              FILE   (WS-DATASET-BAJREL)                                05275799
              FROM   (CB-RELA)                                          05275899
              RIDFLD (CB-CLAVE-REL)                                     05275999
              LENGTH (WS-DATASET-BAJREL-LEN)                            05276099
              RESP   (WS-RESP)                                          05276199
              RESP2  (WS-RESP2)                                         05276299
           END-EXEC.                                                    05276399
                                                                        05277199
       8500F-WRI-BAJ-REL. EXIT.                                         05277299
                                                                        05277399
      *---------------------------------------------------------------- 05277499
      * PROCESO PARA UTILIZAR EL MODO PRE-CONVERSACIONAL.               05277599
      *---------------------------------------------------------------- 05277699
       9000I-RETURN-TRANSID.                                            05277799
                                                                        05277899
           MOVE LENGTH OF WS-COMMAREA TO WS-COMAR-LONG.                 05277999
                                                                        05278099
           EXEC CICS                                                    05278199
              RETURN                                                    05278299
              TRANSID  ('S654')                                         05278399
              COMMAREA (WS-COMMAREA)                                    05278499
              LENGTH(WS-COMAR-LONG)                                     05278599
           END-EXEC.                                                    05278699
                                                                        05278799
       9000F-RETURN-TRANSID. EXIT.                                      05278899
                                                                        05278999
      *---------------------------------------------------------------- 05279099
      * PROCESO COMMIT.                                                 05279199
      *---------------------------------------------------------------- 05279299
       9100I-PROCESO-COMMIT.                                            05279399
                                                                        05279499
           EXEC CICS                                                    05279599
              SYNCPOINT                                                 05279699
           END-EXEC.                                                    05279799
                                                                        05279899
       9100F-PROCESO-COMMIT. EXIT.                                      05279999
                                                                        05280099
      *---------------------------------------------------------------- 05280199
      * PROCESO ROLLBACK.                                               05280299
      *---------------------------------------------------------------- 05280399
       9120I-PROCESO-ROLLBACK.                                          05280499
                                                                        05280599
           EXEC CICS SYNCPOINT                                          05280699
               ROLLBACK                                                 05280799
           END-EXEC.                                                    05280899
                                                                        05280999
       9120F-PROCESO-ROLLBACK. EXIT.                                    05281099
                                                                        05281199
      *---------------------------------------------------------------- 05281299
      * VISUALIZAR MENSAJE EN PANTALLA.                                 05281399
      *---------------------------------------------------------------- 05281499
       9500I-VISUALIZAR-MENSAJE.                                        05281599
                                                                        05281699
           PERFORM 1400I-DATE-TIME                                      05281799
              THRU 1400F-DATE-TIME                                      05281899
                                                                        05281999
           MOVE LENGTH OF MCSA654O TO WS-SEND-MAP-LONG                  05282099
                                                                        05282199
           PERFORM 1300I-SEND-MAP                                       05282299
              THRU 1300F-SEND-MAP                                       05282399
                                                                        05282499
           PERFORM 9000I-RETURN-TRANSID                                 05282599
              THRU 9000F-RETURN-TRANSID.                                05282699
                                                                        05282799
       9500F-VISUALIZAR-MENSAJE. EXIT.                                  05282899
                                                                        05282999
      *---------------------------------------------------------------- 05283099
      * VISUALIZAR MENSAJE DE ERROR.                                    05283199
      *---------------------------------------------------------------- 05283299
       9900I-VISUALIZAR-ERROR.                                          05283399
                                                                        05283499
           EXEC CICS                                                    05283599
              SEND CONTROL ERASE                                        05283699
           END-EXEC.                                                    05283799
                                                                        05283899
           MOVE WS-MAP-MSG TO MSSGO                                     05283999
                                                                        05284099
           EXEC CICS                                                    05284199
              SEND TEXT                                                 05284299
              FROM (WS-MAP-MSG)                                         05284399
           END-EXEC.                                                    05284499
                                                                        05284599
       9900F-VISUALIZAR-ERROR. EXIT.                                    05284699
                                                                        05284799
      *---------------------------------------------------------------- 05284899
      * PROCESO PARA VOLVER CON ERROR AL GRABAR, ACTUALIZAR, ETC.       05284999
      *---------------------------------------------------------------- 05285099
       9950I-VOLVER-CON-ERROR.                                          05285199
                                                                        05285299
           MOVE 1  TO WS-PASO-PANTALLA                                  05285599
           MOVE DFHDFHI TO TECPF5F                                      05285699
                                                                        05285799
           PERFORM 9500I-VISUALIZAR-MENSAJE                             05286799
              THRU 9500F-VISUALIZAR-MENSAJE.                            05286899
                                                                        05286999
       9950F-VOLVER-CON-ERROR. EXIT.                                    05287099
                                                                        05287199
      *---------------------------------------------------------------- 05287299
      * PROCESO PARA VOLVER CON PF12.                                   05287399
      *---------------------------------------------------------------- 05287499
       9999I-VOLVER.                                                    05287599
                                                                        05287699
           EXEC CICS                                                    05287799
              SEND CONTROL ERASE                                        05287899
           END-EXEC                                                     05287999
                                                                        05288099
           EXEC CICS XCTL                                               05289099
                PROGRAM ('PCSAXT54')                                    05290099
           END-EXEC.                                                    05300099
                                                                        05310099
       9999F-VOLVER. EXIT.                                              05360099
                                                                        05370099

