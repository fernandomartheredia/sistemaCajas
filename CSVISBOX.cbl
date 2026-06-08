       IDENTIFICATION DIVISION.                                         00010001
SMR    PROGRAM-ID CSVISBOX.                                             00020040
       AUTHOR SMKRALJEVIC.                                              00030001
                                                                        00040001
      ******************************************************************00050001
      *  SISTEMA DE CAJAS DE SEGURIDAD                                 *00060001
      *                                                                *00070001
      *  PROGRAMA LISTADOR DE VISITAS A CAJAS DE SEGURIDAD             *00080001
      *  CORTE DE CONTROL POR NRO DE CAJA DE SEGURIDAD                 *00090030
SMR   *  CON SQL EMBEBIDO                                              *00091040
      *                                                                *00100001
      ******************************************************************00110001
SMR   *  FECHA || 26/12/2023                                           *00120040
      ******************************************************************00130001
                                                                        00140001
       ENVIRONMENT DIVISION.                                            00150001
       CONFIGURATION SECTION.                                           00160001
       SPECIAL-NAMES.                                                   00170001
             DECIMAL-POINT IS COMMA.                                    00180041
                                                                        00190001
       INPUT-OUTPUT SECTION.                                            00200001
       FILE-CONTROL.                                                    00210001
                                                                        00220001
SMR   * EL ARCHIVO ALU0054.VISITAS.KSDS.VSAM SE REEMPLAZA POR LA        00230040
SMR   * TABLA DB2 ALU0054.CSATENC                                       00230140
                                                                        00230240
      * LAYOUT FILE VISITAS                                             00231001
SMR   *    SELECT VISITA ASSIGN DDVISIT                                 00232040
SMR   *    ORGANIZATION IS INDEXED                                      00233040
SMR   *    ACCESS MODE IS SEQUENTIAL                                    00234040
SMR   *    RECORD KEY IS KEY-VISIT                                      00235040
SMR   *    ALTERNATE KEY KEY-VISIT-ALT WITHOUT DUPLICATES               00236040
SMR   *    FILE STATUS IS WS-FS-VISIT.                                  00237040
                                                                        00238001
                                                                        00239001
      * LAYOUT FILE LISTADO DE VISITAS POR FECHA                        00240001
                                                                        00250001
           SELECT LISTADO ASSIGN DDLISTA                                00260001
               FILE STATUS IS WS-FS-LISTA.                              00270001
                                                                        00280001
                                                                        00290001
       DATA DIVISION.                                                   00300001
       FILE SECTION.                                                    00310001
                                                                        00320001
SMR   *FD VISITA.                                                       00330040
SMR   *01 REG-VISIT.                                                    00340040
SMR   *   03 FILLER              PIC X(13).                             00350040
SMR   *   03 KEY-VISIT.                                                 00360040
SMR   *      05 KEY-NROBOX-VIS   PIC 9(03).                             00370040
SMR   *      05 KEY-DATE-VIS     PIC 9(08).                             00380040
SMR   *      05 KEY-HOUR-VIS     PIC 9(06).                             00390040
SMR   *   03 FILLER              PIC X(50).                             00400040
                                                                        00410001
       FD LISTADO                                                       00420001
           BLOCK CONTAINS 0 RECORDS                                     00430001
           RECORDING MODE IS F.                                         00440001
                                                                        00450001
       01 REG-LISTA              PIC X(132).                            00460001
                                                                        00470001
                                                                        00480001
      ******************************************************************00490001
       WORKING-STORAGE SECTION.                                         00500001
      ******************************************************************00510001
                                                                        00511001
       77 FILLER          PIC X(26) VALUE '* BEGIN WORKING-STORAGE *'.  00520001
       77 FILLER          PIC X(26) VALUE '* CODIGOS RETORNO FILES  *'. 00530001
                                                                        00540001
       77 WS-COUNT-LINE   PIC 99             VALUE 68.                  00550001
       77 WS-COUNT-PAGE   PIC 99             VALUE 01.                  00560001
       77 WS-COUNT-VIS    PIC 9(05)          VALUE ZEROS.               00570003
       77 WS-TOT-VIS      PIC 9(05)          VALUE ZEROS.               00580003
                                                                        00581003
      ********************* FILE STATUS ********************************00590001
      * NO SE CONTROLA FILE STATUS DEL ARCHIVO REEMPLAZADO              00591040
                                                                        00592040
SMR   *77 WS-FS-VISIT     PIC XX    VALUE SPACES.                       00600040
       77 WS-FS-LISTA     PIC XX    VALUE SPACES.                       00650001
                                                                        00690001
      ********************** END READ **********************************00700001
       01  WS-END-READ      PIC X.                                      00710001
           88 WS-EOF                  VALUE 'Y'.                        00720001
           88 WS-NOT-EOF              VALUE 'N'.                        00730001
                                                                        00740001
       01  WS-END-PROC      PIC X.                                      00740140
           88 WS-EOP                  VALUE 'Y'.                        00740240
           88 WS-NOT-EOP              VALUE 'N'.                        00740340
      ********************* SWITCHES ********************************** 00741001
                                                                        00742002
       77 WS-READING        PIC X.                                      00750001
          88 WS-READ                  VALUE 'Y'.                        00760001
          88 WS-NOT-READ              VALUE 'N'.                        00770001
                                                                        00780001
                                                                        00790001
      ********************** ACCEPTED DATE *****************************00800001
                                                                        00810001
       01 WS-DATE-ACCEPT.                                               00820001
          03 WS-ACC-YEAR               PIC 9(2).                        00830001
          03 WS-ACC-MONTH              PIC 9(2).                        00840001
          03 WS-ACC-DAY                PIC 9(2).                        00850001
                                                                        00860001
       01 WS-CENTURY.                                                   00870001
          03 WS-CENT                   PIC 9(2)       VALUE 20.         00880001
          03 WS-CENT-YEAR              PIC 9(2).                        00890001
                                                                        00900001
       01 WS-FILLED-BLANK              PIC X(133)     VALUE ALL ' '.    00910001
                                                                        00911030
       01 WS-IDBOX-PREV                PIC 9(03)      VALUE ZEROS.      00912030
                                                                        00920001
       01 WS-DATE-VIS.                                                  00930040
          03 WS-DATE-VIS-YEAR          PIC 9999           VALUE ZEROS.  00940040
          03 FILLER                    PIC X              VALUE '-'.    00950040
          03 WS-DATE-VIS-MONTH         PIC 99             VALUE ZEROS.  00960040
          03 FILLER                    PIC X              VALUE '-'.    00961040
          03 WS-DATE-VIS-DAY           PIC 99             VALUE ZEROS.  00962040
                                                                        00963040
       01 WS-HOUR-VIS.                                                  00964040
          03 WS-VIS-HOUR               PIC 99             VALUE ZEROS.  00965040
          03 FILLER                    PIC X              VALUE '-'.    00966040
          03 WS-VIS-MIN                PIC 99             VALUE ZEROS.  00967040
          03 FILLER                    PIC X              VALUE '-'.    00968040
          03 WS-VIS-SEC                PIC 99             VALUE ZEROS.  00969040
                                                                        00980001
      ********************** LAYOUTS FILES  ****************************00990001
                                                                        01000001
       01 WS-FILLED             PIC X(132) VALUE ALL '*'.               01001030
                                                                        01002030
       01 WS-TITLE-CENTRAL.                                             01003030
          03 FILLER             PIC X(02)  VALUE '* '.                  01004030
          03 WS-NAME-PGM        PIC X(08)  VALUE 'PGMXXXXX'.            01005030
          03 FILLER             PIC X(36)  VALUE SPACES.                01006030
          03 WS-NAME-LIS        PIC X(40)  VALUE SPACES.                01007030
          03 FILLER             PIC X(34)  VALUE SPACES.                01008030
          03 WS-TIT-DATE.                                               01009030
             05 WS-DAY          PIC 9(02)  VALUE ZEROS.                 01009130
             05 FILLER          PIC X      VALUE '-'.                   01009230
             05 WS-MONTH        PIC 9(02)  VALUE ZEROS.                 01009330
             05 FILLER          PIC X      VALUE '-'.                   01009430
             05 WS-YEAR         PIC 9(04)  VALUE ZEROS.                 01009530
          03 FILLER             PIC X(02)  VALUE ' *'.                  01009630
                                                                        01009730
       01 WS-TITLE-SECOND.                                              01009830
          03 FILLER             PIC X(118) VALUE '*'.                   01009930
          03 FILLER             PIC X(10)  VALUE 'PAGINA N° '.          01010030
          03 WS-NRO-PAGE        PIC 9(02)  VALUE ZEROS.                 01011030
          03 FILLER             PIC X(02)  VALUE ' *'.                  01012030
                                                                        01013030
       01 WS-TITLE-IDBOX.                                               01014035
          03 FILLER             PIC X(02)  VALUE '* '.                  01015030
          03 FILLER             PIC X(13)  VALUE 'NRO DE CAJA: '.       01016030
          03 WS-IDBOX           PIC ZZ9    VALUE ZEROS.                 01017030
                                                                        01018030
SMR   * COPY TITULO2.                                                   01020040
SMR   * COPY CSVISIT.                                                   01030040
SMR   * COPY CSCLIEN.                                                   01040040
                                                                        01050001
SMR   ******************************************************************01051040
SMR   * SQLCODES                                                       *01052040
SMR   ******************************************************************01053040
SMR    77  WS-SQLCODE          PIC +++999     USAGE DISPLAY VALUE ZEROS.01054040
SMR    77  NOT-FOUND           PIC S9(9)       COMP VALUE  +100.        01055040
                                                                        01056040
SMR   ******************************************************************01057040
SMR   * CONTROL STATUS CURSOR                                          *01058040
SMR   ******************************************************************01059040
                                                                        01059140
SMR    77  WS-STATUS-CURSOR      PIC X.                                 01059240
SMR        88  WS-SI-CURSOR                    VALUE 'V'.               01059340
SMR        88  WS-FIN-CURSOR                   VALUE 'F'.               01059440
                                                                        01059540
SMR   ******************************************************************01059640
SMR   *                                                                *01059740
SMR   * SQL EMBEBIDO - ACCESO A TABLAS DB2 - CURSOR                    *01059840
SMR   *                                                                *01059940
SMR   ******************************************************************01060040
                                                                        01060140
SMR         EXEC SQL                                                    01060240
SMR           INCLUDE SQLCA                                             01060340
SMR         END-EXEC.                                                   01060440
                                                                        01060540
SMR         EXEC SQL                                                    01060640
SMR           INCLUDE CSATENC                                           01060740
SMR         END-EXEC.                                                   01060840
                                                                        01060940
                                                                        01061040
SMR         EXEC SQL                                                    01061140
SMR           DECLARE CUR-VISIT CURSOR                                  01061240
SMR           FOR                                                       01061340
SMR           SELECT CS_TIP_DOC,                                        01061440
SMR                  CS_NRO_DOC,                                        01061540
SMR                  CS_NRO_CAJA,                                       01061640
SMR                  CS_FECHA_INGRESO,                                  01061740
SMR                  CS_HORA_INGRESO,                                   01061840
SMR                  CS_TIP_TITULARIDAD,                                01061940
SMR                  CS_HORA_SALIDA                                     01062040
                                                                        01062140
SMR                FROM ALU0054.CSATENC                                 01062240
SMR                ORDER BY                                             01062340
SMR                CS_NRO_CAJA ASC                                      01062440
                                                                        01062540
SMR         END-EXEC.                                                   01062640
                                                                        01062740
      ********************* LAYOUT IMPRESION ***************************01063001
                                                                        01070001
       01 IMP-SUBTITLE.                                                 01080034
          03 FILLER          PIC X(15) VALUE '     FECHA     '.         01090035
          03 FILLER          PIC X(15) VALUE 'HRA.INGRESO    '.         01100034
          03 FILLER          PIC X(13) VALUE 'HRA.SALIDA   '.           01110034
          03 FILLER          PIC X(12) VALUE 'TIPDOC      '.            01120034
          03 FILLER          PIC X(13) VALUE 'NRODOC       '.           01130034
          03 FILLER          PIC X(09) VALUE 'TIT-AUT  '.               01140034
                                                                        01150034
       01 IMP-LINE.                                                     01160034
          03 IMP-LIN-ONE     PIC X(36) VALUE ALL '-'.                   01170034
          03 IMP-LI-TWO      PIC X(02) VALUE '><'.                      01180034
          03 IMP-LI-THREE    PIC X(38) VALUE ALL '-'.                   01190038
                                                                        01200034
       01 IMP-DETAIL.                                                   01210034
          03 FILLER              PIC X(02) VALUE '  '.                  01220035
          03 IMP-DATE-VIS.                                              01230035
             05 IMP-VIS-DAY      PIC 9(02) VALUE ZEROS.                 01231035
             05 FILLER           PIC X     VALUE '-'.                   01232035
             05 IMP-VIS-MONTH    PIC 9(02) VALUE ZEROS.                 01233035
             05 FILLER           PIC X     VALUE '-'.                   01234035
             05 IMP-VIS-YEAR     PIC 9(04) VALUE ZEROS.                 01235035
          03 SEP01               PIC X(05) VALUE '     '.               01240035
          03 IMP-HOUR.                                                  01250034
             05 IMP-VIS-HOUR     PIC 9(02) VALUE ZEROS.                 01260034
             05 SEP05            PIC X     VALUE ':'.                   01270034
             05 IMP-VIS-MIN      PIC 9(02) VALUE ZEROS.                 01280034
             05 SEP06            PIC X     VALUE ':'.                   01290034
             05 IMP-VIS-SEC      PIC 9(02) VALUE ZEROS.                 01300034
          03 SEP07               PIC X(06) VALUE '      '.              01310034
          03 IMP-HRDEPART.                                              01320034
             05 IMP-DEP-HOUR     PIC 9(02) VALUE ZEROS.                 01330034
             05 SEP08            PIC X     VALUE ':'.                   01340034
             05 IMP-DEP-MIN      PIC 9(02) VALUE ZEROS.                 01350034
             05 SEP09            PIC X     VALUE ':'.                   01360034
             05 IMP-DEP-SEC      PIC 9(02) VALUE ZEROS.                 01370034
          03 SEP10               PIC X(06) VALUE '      '.              01380034
          03 IMP-TIPDOC          PIC X(02) VALUE ZEROS.                 01390034
          03 SEP11               PIC X(05) VALUE '     '.               01400034
          03 IMP-NRODOC          PIC 9(11) VALUE ZEROS.                 01410034
          03 SEP12               PIC X(03) VALUE '   '.                 01420034
          03 IMP-TITAUT          PIC X(10) VALUE SPACES.                01430034
                                                                        01440034
       01 SUBTOTAL.                                                     01504234
          03 FILLER              PIC X(20)                              01504334
                                 VALUE '* SUBTOTAL VISITAS: '.          01504434
          03 WS-SUBTOT-VIS       PIC Z(04)9 VALUE ZEROS.                01504534
                                                                        01504634
       01 TOTAL.                                                        01504734
          03 FILLER              PIC X(20)  VALUE '* TOTAL VISITAS: '.  01504834
          03 WS-TOTAL-VIS        PIC Z(04)9 VALUE ZEROS.                01504934
                                                                        01505003
      ******************************************************************01510001
       PROCEDURE DIVISION.                                              01520001
      ******************************************************************01530001
                                                                        01540001
      ******************************************************************01550001
      *  CUERPO PRINCIPAL DEL PROGRAMA                                 *01560001
      ******************************************************************01570001
                                                                        01571001
       MAIN-PROGRAM-BEGIN.                                              01580001
                                                                        01590001
           PERFORM 1000I-BEGIN THRU                                     01600001
                   1000F-BEGIN.                                         01610001
                                                                        01620001
           PERFORM 2000I-PROCESS THRU                                   01630001
                   2000F-PROCESS UNTIL WS-EOP.                          01640040
                                                                        01650001
           PERFORM 9999I-END THRU                                       01660003
                   9999F-END.                                           01670003
                                                                        01680001
       MAIN-PROGRAM-FINAL.                                              01690001
                                                                        01700001
           GOBACK.                                                      01710001
                                                                        01720001
                                                                        01730001
      ******************************************************************01740001
      * BEGIN OPEN FILES AND FIRST READ                                *01750001
      ******************************************************************01760001
                                                                        01770001
       1000I-BEGIN.                                                     01780001
                                                                        01790001
           SET WS-NOT-READ TO TRUE.                                     01800001
                                                                        01801002
      ******************************************************************01813002
      * TOMA LA FECHA DEL SISTEMA                                      *01820002
      ******************************************************************01830002
                                                                        01831002
           ACCEPT WS-DATE-ACCEPT FROM DATE.                             01840001
                                                                        01841005
           MOVE WS-ACC-YEAR    TO WS-CENT-YEAR.                         01842005
           MOVE WS-ACC-DAY     TO WS-DAY.                               01843005
           MOVE WS-ACC-MONTH   TO WS-MONTH.                             01844005
           MOVE WS-CENTURY     TO WS-YEAR.                              01845005
                                                                        01850001
           SET WS-NOT-EOP TO TRUE.                                      01860040
                                                                        01861002
                                                                        01870001
      ******************************************************************01870102
      * ABRIR ARCHIVOS                                                 *01870202
      ******************************************************************01870302
                                                                        01870402
           PERFORM 1100I-OPEN-FILES THRU                                01871002
                   1100F-OPEN-FILES                                     01880002
                                                                        01880102
                                                                        01880202
      ******************************************************************01880302
      * LEER ARCHIVO DE VISITA                                         *01880402
      ******************************************************************01880502
                                                                        01880602
SMR   *    PERFORM 2100I-READ-FILE THRU                                 01880740
SMR   *            2100F-READ-FILE                                      01880840
                                                                        01880902
SMR        PERFORM 2100I-FETCH-TABLE THRU                               01881040
SMR                2100F-FETCH-TABLE                                    01881140
                                                                        01881202
      ******************************************************************01881302
      * SI ES FIN DE ARCHIVO - ARCHIVO VACIO                           *01881402
      ******************************************************************01881502
                                                                        01881602
           IF WS-EOP                                                    01881740
                                                                        01881802
              DISPLAY 'TABLA VACIA'                                     01881940
                                                                        01882002
                                                                        01882102
           END-IF                                                       01882202
                                                                        01882302
                                                                        01882402
SMR   ******************************************************************01882540
SMR   * GUARDAR LA CAJA DEL PRIMER REGISTRO DE VISITA LEIDO            *01882642
SMR   ******************************************************************01882740
                                                                        01882802
SMR   *    MOVE VI-NRO-CAJA-VIS TO WS-IDBOX-PREV                        01882940
SMR   *    MOVE WS-IDBOX-PREV   TO WS-IDBOX                             01883040
                                                                        01884340
SMR   ******************************************************************01884440
SMR   * GUARDAR LA CAJA DE LA PRIMERA FILA RECUPERADA DE LA TABLA      *01884542
SMR   ******************************************************************01884640
                                                                        01884740
SMR        MOVE AT-CS-NRO-CAJA  TO WS-IDBOX-PREV                        01884840
SMR        MOVE WS-IDBOX-PREV   TO WS-IDBOX                             01884940
                                                                        01885040
      ******************************************************************01885102
      * INFORMAR CABECERAS                                             *01885229
      ******************************************************************01885302
                                                                        01885402
           MOVE 'LISTADO DE VISITAS POR CAJA DE SEGURIDAD'              01885539
                           TO WS-NAME-LIS.                              01885602
                                                                        01885702
           MOVE 'CSVISBOX' TO WS-NAME-PGM.                              01885840
                                                                        01885902
                                                                        01886002
      ******************************************************************01886102
      * IMPRIMIR CABECERAS                                             *01886213
      ******************************************************************01886302
                                                                        01886402
           PERFORM 6500I-PRINT-TITLE THRU                               01886503
                   6500F-PRINT-TITLE.                                   01886603
                                                                        01886702
           PERFORM 6550I-PRINT-TITLE THRU                               01886844
                   6550F-PRINT-TITLE.                                   01886944
       1000F-BEGIN. EXIT.                                               01887002
      *----------------------------><----------------------------------*01887103
                                                                        01887202
                                                                        01887302
SMR   ******************************************************************01887440
SMR   * APERTURA DE LOS ARCHIVOS NECESARIOS PARA EL PROGRAMA           *01887540
SMR   ******************************************************************01887640
                                                                        01887702
SMR   ******************************************************************01887840
SMR   * APERTURA DE ARCHIVO DE SALIDA Y CURSOR DE VISITAS              *01887940
SMR   ******************************************************************01888040
                                                                        01888140
       1100I-OPEN-FILES.                                                01888202
                                                                        01889002
SMR   *    OPEN INPUT VISITA.                                           01910040
                                                                        01920001
SMR   *    IF WS-FS-VISIT IS NOT EQUAL '00'                             01930040
                                                                        01940001
SMR   *       DISPLAY 'ERROR EN OPEN VISITA= ' WS-FS-VISIT              01950040
SMR   *       MOVE 9999 TO RETURN-CODE                                  01960040
SMR   *       SET WS-EOF TO TRUE                                        01970040
                                                                        01980001
SMR   *    END-IF.                                                      01990040
                                                                        02000001
                                                                        02010001
           OPEN OUTPUT LISTADO.                                         02020001
                                                                        02030001
           IF WS-FS-LISTA IS NOT EQUAL '00'                             02040001
              DISPLAY 'ERROR EN OPEN LISTADO = ' WS-FS-LISTA            02050001
              MOVE 9999 TO RETURN-CODE                                  02060001
              SET WS-EOF TO TRUE                                        02070001
           END-IF.                                                      02080041
                                                                        02080141
SMR        EXEC SQL                                                     02081040
SMR           OPEN CUR-VISIT                                            02082040
SMR        END-EXEC.                                                    02083040
                                                                        02084040
SMR        IF SQLCODE NOT EQUAL ZEROS                                   02085040
SMR           MOVE SQLCODE TO WS-SQLCODE                                02086040
SMR           DISPLAY 'ERROR OPEN CURSOR = ' WS-SQLCODE                 02087040
SMR           SET  WS-EOP TO TRUE                                       02088040
SMR        END-IF.                                                      02089040
                                                                        02100001
       1100F-OPEN-FILES. EXIT.                                          02101002
      *-------------------------------><-------------------------------*02102003
                                                                        02200002
                                                                        02200102
      ******************************************************************02200202
      * SE REALIZA EL TRATAMIENTO DE LOS DATOS:                        *02200302
      * ESCRIBIMOS LAS LINEAS DE DETALLE, LOS SUBTOTALES               *02200403
      * Y CONTROLAMOS LOS SALTOS DE PAGINA                             *02200503
      ******************************************************************02200602
                                                                        02200702
       2000I-PROCESS.                                                   02200802
                                                                        02200903
           IF WS-COUNT-LINE GREATER THAN 64 THEN                        02201203
                                                                        02201303
              PERFORM 6500I-PRINT-TITLE THRU                            02201403
                      6500F-PRINT-TITLE                                 02201503
                                                                        02201603
              PERFORM 6550I-PRINT-TITLE THRU                            02201744
                      6550F-PRINT-TITLE                                 02201844
                                                                        02201944
           END-IF.                                                      02202003
                                                                        02202103
           ADD 1 TO WS-COUNT-LINE                                       02202204
                                                                        02202303
           WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1                 02202403
                                                                        02202503
SMR        IF AT-CS-NRO-CAJA IS NOT EQUAL TO WS-IDBOX-PREV              02202641
                                                                        02202703
              PERFORM 6600I-WRITE-SUBTOTAL THRU                         02202803
                      6600F-WRITE-SUBTOTAL                              02202903
                                                                        02203003
              WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1              02203303
                                                                        02203403
              MOVE AT-CS-NRO-CAJA TO WS-IDBOX-PREV                      02203541
              MOVE WS-IDBOX-PREV   TO WS-IDBOX                          02203637
                                                                        02204728
              PERFORM 6550I-PRINT-TITLE THRU                            02205144
                      6550F-PRINT-TITLE                                 02205244
                                                                        02205344
              MOVE ZEROES TO WS-COUNT-VIS                               02205416
                                                                        02205503
           END-IF.                                                      02205603
                                                                        02205703
                                                                        02205824
           PERFORM 6700I-INFORM-DETAIL THRU                             02205903
                   6700F-INFORM-DETAIL                                  02206003
                                                                        02206103
           PERFORM 6800I-WRITE-DETAIL THRU                              02206203
                   6800F-WRITE-DETAIL                                   02206303
                                                                        02206403
SMR   *   PERFORM 2100I-READ-FILE THRU                                  02206540
SMR   *            2100F-READ-FILE.                                     02206640
                                                                        02206703
           PERFORM 2100I-FETCH-TABLE THRU                               02206840
                   2100F-FETCH-TABLE.                                   02206940
                                                                        02207040
       2000F-PROCESS. EXIT.                                             02207102
      *-------------------------------><-------------------------------*02207203
                                                                        02207302
                                                                        02207402
SMR   ******************************************************************02207541
SMR   * LECTURA DEL ARCHIVO DE VISITA EN REGISTRO DE LA COPY CSVISIT   *02207641
SMR   ******************************************************************02207741
                                                                        02208002
SMR   *2100I-READ-FILE.                                                 02210041
                                                                        02213002
SMR   *    READ VISITA INTO REG-CAJA-VIS.                               02214041
                                                                        02214102
SMR   *    EVALUATE WS-FS-VISIT                                         02215041
                                                                        02215102
SMR   *    WHEN '00'                                                    02216041
                                                                        02217002
SMR   *         SET WS-READ TO TRUE                                     02218041
                                                                        02219002
SMR   *         CONTINUE                                                02219141
                                                                        02219202
SMR   *    WHEN '10'                                                    02219341
                                                                        02219402
SMR   *          PERFORM 3000I-LAST-REGISTER THRU                       02219541
SMR   *                  3000F-LAST-REGISTER                            02219641
                                                                        02220202
SMR   *         SET WS-EOF TO TRUE                                      02220541
                                                                        02220602
SMR   *    WHEN OTHER                                                   02220741
                                                                        02220802
SMR   *         DISPLAY '* ERROR EN LECTURA VISITA = ' WS-FS-VISIT      02220941
                                                                        02221002
SMR   *    END-EVALUATE.                                                02221141
                                                                        02221202
SMR   *2100F-READ-FILE. EXIT.                                           02222041
      *-------------------------------><-------------------------------*02222103
                                                                        02250002
                                                                        02310002
SMR   ******************************************************************02311041
SMR   * FETCH TABLA DB2 CSVISIT                                        *02312041
SMR   ******************************************************************02313041
                                                                        02314041
SMR    2100I-FETCH-TABLE.                                               02315041
                                                                        02316041
SMR         EXEC SQL                                                    02317041
SMR           FETCH  CUR-VISIT                                          02318041
SMR            INTO                                                     02319041
SMR                  :AT-CS-TIP-DOC,                                    02319141
SMR                  :AT-CS-NRO-DOC,                                    02319241
SMR                  :AT-CS-NRO-CAJA,                                   02319341
SMR                  :AT-CS-FECHA-INGRESO,                              02319441
SMR                  :AT-CS-HORA-INGRESO,                               02319541
SMR                  :AT-CS-TIP-TITULARIDAD,                            02319641
SMR                  :AT-CS-HORA-SALIDA                                 02319741
SMR         END-EXEC.                                                   02319841
                                                                        02319941
SMR        EVALUATE SQLCODE                                             02320041
                                                                        02320141
SMR        WHEN ZEROS                                                   02320241
                                                                        02320341
SMR   *         SET WS-READ TO TRUE                                     02320441
                                                                        02320541
SMR             CONTINUE                                                02320641
                                                                        02320741
SMR        WHEN +100                                                    02320841
                                                                        02320941
SMR              PERFORM 3000I-LAST-ROW THRU                            02321041
SMR                      3000F-LAST-ROW                                 02321141
                                                                        02321241
SMR             SET WS-EOP TO TRUE                                      02321341
                                                                        02321441
SMR        WHEN OTHER                                                   02321541
                                                                        02321641
SMR             DISPLAY '* ERROR EN FETCH CSATENC = ' WS-SQLCODE        02321743
                                                                        02321841
SMR        END-EVALUATE.                                                02321941
                                                                        02322041
SMR    2100F-FETCH-TABLE. EXIT.                                         02322141
      *-------------------------------><-------------------------------*02322241
                                                                        02322302
      ******************************************************************02322403
      * FINALIZA EJECUCION DEL PROGRAMA BATCH                          *02322503
      ******************************************************************02322603
                                                                        02322703
SMR   *3000I-LAST-REGISTER.                                             02322841
                                                                        02322903
SMR   *    MOVE VI-NRO-CAJA-VIS TO WS-IDBOX-PREV                        02323041
SMR   *    MOVE WS-IDBOX-PREV   TO WS-IDBOX                             02323141
                                                                        02323237
                                                                        02323315
SMR   *    IF WS-COUNT-LINE GREATER THAN 64 THEN                        02323441
                                                                        02323503
SMR   *       PERFORM 6500I-PRINT-TITLE THRU                            02323641
SMR   *               6500F-PRINT-TITLE                                 02323741
                                                                        02323803
SMR   *       PERFORM 6600I-WRITE-SUBTOTAL THRU                         02323941
SMR   *               6600F-WRITE-SUBTOTAL                              02324041
                                                                        02324103
SMR   *       PERFORM 6900I-WRITE-TOTAL THRU                            02324241
SMR   *               6900F-WRITE-TOTAL                                 02324341
                                                                        02324403
SMR   *    ELSE                                                         02324541
                                                                        02324603
SMR   *       PERFORM 6600I-WRITE-SUBTOTAL THRU                         02324741
SMR   *               6600F-WRITE-SUBTOTAL                              02324841
                                                                        02324903
SMR   *       PERFORM 6900I-WRITE-TOTAL THRU                            02325041
SMR   *               6900F-WRITE-TOTAL                                 02325141
                                                                        02325203
SMR   *    END-IF.                                                      02325341
                                                                        02325403
                                                                        02325503
SMR   *    PERFORM 9999I-END THRU                                       02325641
SMR   *            9999F-END.                                           02325741
                                                                        02325803
SMR   *    STOP RUN.                                                    02325941
                                                                        02326003
SMR   *3000F-LAST-REGISTER. EXIT.                                       02326141
      *-------------------------------><-------------------------------*02326203
                                                                        02326303
                                                                        02326403
SMR    3000I-LAST-ROW.                                                  02326541
                                                                        02326641
SMR        MOVE AT-CS-NRO-CAJA  TO WS-IDBOX-PREV                        02326741
SMR        MOVE WS-IDBOX-PREV   TO WS-IDBOX                             02326841
                                                                        02326941
                                                                        02327041
SMR        IF WS-COUNT-LINE GREATER THAN 64 THEN                        02327141
                                                                        02327241
SMR           PERFORM 6550I-PRINT-TITLE THRU                            02327344
SMR                   6550F-PRINT-TITLE                                 02327444
                                                                        02327541
SMR           PERFORM 6600I-WRITE-SUBTOTAL THRU                         02327641
SMR                   6600F-WRITE-SUBTOTAL                              02327741
                                                                        02327841
SMR           PERFORM 6900I-WRITE-TOTAL THRU                            02327941
SMR                   6900F-WRITE-TOTAL                                 02328041
                                                                        02328141
SMR        ELSE                                                         02328241
                                                                        02328341
SMR           PERFORM 6600I-WRITE-SUBTOTAL THRU                         02328441
SMR                   6600F-WRITE-SUBTOTAL                              02328541
                                                                        02328641
SMR           PERFORM 6900I-WRITE-TOTAL THRU                            02328741
SMR                   6900F-WRITE-TOTAL                                 02328841
                                                                        02328941
SMR        END-IF.                                                      02329041
                                                                        02329141
                                                                        02329241
SMR        PERFORM 9999I-END THRU                                       02329341
SMR                9999F-END.                                           02329441
                                                                        02329541
SMR        STOP RUN.                                                    02329641
                                                                        02329741
SMR    3000F-LAST-ROW. EXIT.                                            02329841
                                                                        02329903
      ******************************************************************02330003
      * PARRAFO QUE IMPRIME LAS CABECERAS                              *02330103
      ******************************************************************02330203
                                                                        02330303
       6500I-PRINT-TITLE.                                               02330403
      *    COPY TITIMP5.                                                02330535
           MOVE 5 TO WS-COUNT-LINE.                                     02330635
           MOVE WS-COUNT-PAGE TO WS-NRO-PAGE                            02330735
           ADD 1 TO WS-COUNT-PAGE.                                      02330844
                                                                        02330935
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02331035
                                                                        02331135
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02331235
              SET WS-EOF TO TRUE                                        02331335
                                                                        02331435
           ELSE                                                         02331535
                                                                        02331635
              WRITE REG-LISTA FROM WS-FILLED AFTER PAGE                 02331735
                                                                        02331835
           END-IF.                                                      02331935
                                                                        02332035
                                                                        02332135
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02332235
                                                                        02332335
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02332435
              SET WS-EOF TO TRUE                                        02332535
                                                                        02332635
           ELSE                                                         02332735
                                                                        02332835
              WRITE REG-LISTA FROM WS-TITLE-CENTRAL AFTER 1             02332935
                                                                        02333035
           END-IF.                                                      02333135
                                                                        02333235
                                                                        02333335
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02333435
                                                                        02333535
             DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA            02333635
              SET WS-EOF TO TRUE                                        02333735
                                                                        02333835
           ELSE                                                         02333935
                                                                        02334035
              WRITE REG-LISTA FROM WS-TITLE-SECOND AFTER 1              02334135
                                                                        02334235
           END-IF.                                                      02334335
                                                                        02334435
       6500F-PRINT-TITLE. EXIT.                                         02334544
      *-------------------------------><-------------------------------*02334644
                                                                        02334735
       6550I-PRINT-TITLE.                                               02334844
                                                                        02334944
           ADD 5 TO WS-COUNT-LINE.                                      02335044
           MOVE WS-COUNT-PAGE TO WS-NRO-PAGE                            02335144
            DISPLAY WS-COUNT-LINE                                       02335244
                                                                        02335344
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02335435
                                                                        02335535
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02335635
              SET WS-EOF TO TRUE                                        02335735
                                                                        02335835
           ELSE                                                         02335935
                                                                        02336035
                  WRITE REG-LISTA FROM WS-TITLE-IDBOX AFTER 1           02336137
                                                                        02336235
           END-IF.                                                      02336335
                                                                        02336435
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02336535
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02336635
              SET WS-EOF TO TRUE                                        02336735
           ELSE                                                         02336835
              WRITE REG-LISTA FROM WS-FILLED AFTER 1                    02336935
           END-IF.                                                      02337035
                                                                        02337135
                                                                        02337235
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02337335
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02337435
              SET WS-EOF TO TRUE                                        02337535
           ELSE                                                         02337635
              WRITE REG-LISTA FROM IMP-SUBTITLE AFTER 1                 02337735
           END-IF.                                                      02337835
                                                                        02337935
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02338035
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02338135
              SET WS-EOF TO TRUE                                        02338235
           ELSE                                                         02338335
              WRITE REG-LISTA FROM IMP-LINE AFTER 1                     02338435
           END-IF.                                                      02338535
                                                                        02338637
           ADD 1 TO WS-COUNT-LINE .                                     02338844
                                                                        02338944
       6550F-PRINT-TITLE. EXIT.                                         02339044
      *-------------------------------><-------------------------------*02339144
                                                                        02339237
                                                                        02339303
                                                                        02339403
                                                                        02339503
      ******************************************************************02339603
      * ESCRIBIR SUBTOTAL DE VISITAS EN LA FECHA                       *02339703
      ******************************************************************02339803
                                                                        02339903
       6600I-WRITE-SUBTOTAL.                                            02340003
                                                                        02340103
           MOVE WS-COUNT-VIS TO WS-SUBTOT-VIS                           02340203
                                                                        02340335
           WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1                 02340435
                                                                        02340503
           WRITE REG-LISTA FROM SUBTOTAL AFTER ADVANCING 2 LINES.       02340604
                                                                        02340703
       6600F-WRITE-SUBTOTAL. EXIT.                                      02340803
      *-------------------------------><-------------------------------*02340903
                                                                        02341003
                                                                        02341103
                                                                        02341203
      ******************************************************************02341303
      * INFORMA LOS DETALLES DE LA VISITA A UNA CAJA DE SEGURIDAD      *02341403
      ******************************************************************02341503
                                                                        02341603
       6700I-INFORM-DETAIL.                                             02341703
                                                                        02341803
SMR   *    MOVE VI-TIP-DOC-VIS      TO IMP-TIPDOC                       02341941
SMR   *    MOVE VI-NRO-DOC-VIS      TO IMP-NRODOC                       02342041
SMR   *    MOVE VI-NRO-CAJA-VIS     TO IMP-IDBOX                        02342141
SMR        MOVE AT-CS-TIP-DOC       TO IMP-TIPDOC                       02342241
SMR        MOVE AT-CS-NRO-DOC       TO IMP-NRODOC                       02342341
           MOVE AT-CS-FECHA-INGRESO TO WS-DATE-VIS                      02342441
           MOVE WS-DATE-VIS-YEAR    TO IMP-VIS-YEAR                     02342541
           MOVE WS-DATE-VIS-MONTH   TO IMP-VIS-MONTH                    02342641
           MOVE WS-DATE-VIS-DAY     TO IMP-VIS-DAY                      02342741
SMR   *    MOVE VI-HORA-VIS         TO WS-HOUR-VIS                      02342841
SMR        MOVE AT-CS-HORA-INGRESO  TO WS-HOUR-VIS                      02342941
           MOVE WS-VIS-HOUR         TO IMP-VIS-HOUR                     02343003
           MOVE WS-VIS-MIN          TO IMP-VIS-MIN                      02343103
           MOVE WS-VIS-SEC          TO IMP-VIS-SEC                      02343203
                                                                        02343335
           EVALUATE AT-CS-TIP-TITULARIDAD                               02343441
                                                                        02343535
           WHEN 'T'                                                     02343635
                                                                        02343735
               MOVE 'TITULAR' TO IMP-TITAUT                             02343835
                                                                        02343935
           WHEN 'A'                                                     02344035
                                                                        02344135
               MOVE 'AUTORIZADO' TO IMP-TITAUT                          02344235
                                                                        02344335
           END-EVALUATE.                                                02344435
                                                                        02344535
SMR   *    MOVE VI-HORA-SALIDA      TO WS-HOUR-VIS                      02344641
           MOVE AT-CS-HORA-SALIDA   TO WS-HOUR-VIS                      02344741
           MOVE WS-VIS-HOUR         TO IMP-DEP-HOUR                     02344803
           MOVE WS-VIS-MIN          TO IMP-DEP-MIN                      02344903
           MOVE WS-VIS-SEC          TO IMP-DEP-SEC.                     02345003
                                                                        02345103
       6700F-INFORM-DETAIL. EXIT.                                       02345203
                                                                        02345303
      *-------------------------------><-------------------------------*02345403
                                                                        02345503
                                                                        02345603
                                                                        02345703
      ******************************************************************02345803
      * IMPRIMIR DETALLE DE LA VISITA A UNA CAJA DE SEGURIDAD          *02345903
      ******************************************************************02346003
                                                                        02346103
       6800I-WRITE-DETAIL.                                              02346203
                                                                        02346303
           IF WS-COUNT-LINE GREATER THAN 64 THEN                        02346403
                                                                        02346503
              PERFORM 6500I-PRINT-TITLE THRU                            02346603
                      6500F-PRINT-TITLE                                 02346703
                                                                        02346803
              PERFORM 6550I-PRINT-TITLE THRU                            02346944
                      6550F-PRINT-TITLE                                 02347044
                                                                        02347144
           END-IF.                                                      02347203
                                                                        02347303
           WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1                 02347403
                                                                        02347503
           IF WS-FS-LISTA IS NOT EQUAL "00"                             02347603
              DISPLAY "ERROR EN WRITE LISTADO: "  WS-FS-LISTA           02347703
              SET WS-EOF TO TRUE                                        02347803
                                                                        02347903
           END-IF.                                                      02348003
                                                                        02348103
           ADD 1 TO WS-COUNT-LINE.                                      02348203
                                                                        02348303
           WRITE REG-LISTA FROM IMP-DETAIL AFTER 1                      02348403
           IF WS-FS-LISTA IS NOT EQUAL "00"                             02348503
              DISPLAY "ERROR EN WRITE LISTADO: "  WS-FS-LISTA           02348603
              SET WS-EOF TO TRUE                                        02348703
                                                                        02348803
           END-IF.                                                      02348903
                                                                        02349003
           ADD 1 TO WS-COUNT-LINE.                                      02349103
           ADD 1 TO WS-COUNT-VIS.                                       02349203
           ADD 1 TO WS-TOT-VIS.                                         02349303
                                                                        02349403
       6800F-WRITE-DETAIL. EXIT.                                        02349503
      *-------------------------------><-------------------------------*02349603
                                                                        02349703
                                                                        02349803
                                                                        02349903
      ******************************************************************02350003
      * ESCRIBIR TOTAL DE VISITAS                                      *02350103
      ******************************************************************02350203
                                                                        02350303
       6900I-WRITE-TOTAL.                                               02350403
                                                                        02350503
           MOVE WS-TOT-VIS TO WS-TOTAL-VIS                              02350603
                                                                        02350735
           WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1                 02350835
                                                                        02350903
           WRITE REG-LISTA FROM TOTAL AFTER ADVANCING 2 LINES.          02351004
                                                                        02351103
       6900F-WRITE-TOTAL. EXIT.                                         02351203
      *-------------------------------><-------------------------------*02351303
                                                                        02351403
                                                                        02351503
                                                                        02352003
                                                                        02358036
      ******************************************************************02360002
      * CIERRE DE LOS ARCHIVOS DEL PROGRAMA                            *02361002
      ******************************************************************02362002
                                                                        02363002
       9999I-END.                                                       02370003
                                                                        02380002
SMR   *     CLOSE VISITA.                                               02500041
                                                                        02510002
SMR   *    IF WS-FS-VISIT IS NOT EQUAL '00'                             02520041
SMR   *       DISPLAY 'ERROR EN CLOSE VISITA = ' WS-FS-VISIT            02530041
SMR   *        MOVE 9999 TO RETURN-CODE                                 02540041
SMR   *        SET WS-EOF TO TRUE                                       02550041
SMR   *     END-IF.                                                     02560041
                                                                        02570002
SMR         EXEC SQL CLOSE CUR-VISIT END-EXEC.                          02571041
                                                                        02572041
SMR           IF SQLCODE NOT EQUAL ZEROS                                02573041
SMR              MOVE SQLCODE TO WS-SQLCODE                             02574041
SMR   *          DISPLAY 'ERROR CLOSE CURSOR 1 = ' WS-SQLCODE           02575041
SMR           END-IF.                                                   02576041
                                                                        02580041
            CLOSE LISTADO.                                              02860002
                                                                        02870002
            IF WS-FS-LISTA IS NOT EQUAL '00'                            02880002
               DISPLAY 'ERROR EN CLOSE LISTADO = ' WS-FS-LISTA          02890002
               MOVE 9999 TO RETURN-CODE                                 02900002
               SET WS-EOF TO TRUE                                       02910002
            END-IF.                                                     02920002
                                                                        03020002
       9999F-END. EXIT.                                                 03030003
      *-------------------------------><-------------------------------*03030103

