       IDENTIFICATION DIVISION.                                         00010001
SMR    PROGRAM-ID CSVISFEC.                                             00020037
       AUTHOR SMKRALJEVIC.                                              00030001
                                                                        00040001
      ******************************************************************00050001
      *  SISTEMA DE CAJAS DE SEGURIDAD                                 *00060001
      *                                                                *00070001
      *  PROGRAMA LISTADOR DE VISITAS A CAJAS DE SEGURIDAD             *00080001
      *  CORTE DE CONTROL POR FECHA DE VISITA                          *00090001
      *                                                                *00100001
      ******************************************************************00110001
SMR   *  FECHA || 25/12/2023                                           *00120037
      ******************************************************************00130001
                                                                        00140001
       ENVIRONMENT DIVISION.                                            00150001
       CONFIGURATION SECTION.                                           00160001
       SPECIAL-NAMES.                                                   00170001
           DECIMAL-POINT IS COMMA.                                      00180001
                                                                        00190001
       INPUT-OUTPUT SECTION.                                            00200001
       FILE-CONTROL.                                                    00210001
                                                                        00220001
SMR   * EL ARCHIVO ALU0054.VISITAS.KSDS.VSAM SE REEMPLAZA POR           00230037
SMR   * LA TABLA DB2 ALU0054.CSATENC                                    00230137
                                                                        00230237
      * LAYOUT FILE VISITAS                                             00231001
SMR   *    SELECT VISITA ASSIGN DDVISIT                                 00232037
SMR   *    ORGANIZATION IS INDEXED                                      00233037
SMR   *    ACCESS MODE IS SEQUENTIAL                                    00234037
SMR   *    RECORD KEY IS KEY-VISIT                                      00235037
SMR   *    ALTERNATE KEY KEY-VISIT-ALT WITHOUT DUPLICATES               00236037
SMR   *    FILE STATUS IS WS-FS-VISIT.                                  00237037
                                                                        00238001
                                                                        00239001
      * LAYOUT FILE LISTADO DE VISITAS POR FECHA                        00240001
                                                                        00250001
           SELECT LISTADO ASSIGN DDLISTA                                00260033
               FILE STATUS IS WS-FS-LISTA.                              00270034
                                                                        00280001
                                                                        00290001
       DATA DIVISION.                                                   00300001
       FILE SECTION.                                                    00310001
                                                                        00320001
SMR   *FD VISITA.                                                       00330037
SMR   *01 REG-VISIT.                                                    00340037
SMR   *   03 FILLER              PIC X(13).                             00350037
SMR   *   03 KEY-VISIT.                                                 00360037
SMR   *      05 KEY-NROBOX-VIS   PIC 9(03).                             00370037
SMR   *      05 KEY-DATE-VIS     PIC 9(08).                             00380037
SMR   *      05 KEY-HOUR-VIS     PIC 9(06).                             00390037
SMR   *   03 FILLER              PIC X(50).                             00400037
                                                                        00410001
       FD LISTADO                                                       00420033
           BLOCK CONTAINS 0 RECORDS                                     00430001
           RECORDING MODE IS F.                                         00440001
                                                                        00450001
       01 REG-LISTA             PIC X(132).                             00460033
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
                                                                        00582030
      ********************* FILE STATUS ********************************00590001
                                                                        00591030
SMR   * NO SE CONTROLA FILE STATUS DEL ARCHIVO REEMPLAZADO              00592037
                                                                        00593037
SMR   *77 WS-FS-VISIT     PIC XX    VALUE SPACES.                       00600037
       77 WS-FS-LISTA     PIC XX    VALUE SPACES.                       00650001
                                                                        00690001
      ********************** END READ **********************************00700001
       01  WS-END-READ      PIC X.                                      00710001
           88 WS-EOF                  VALUE 'Y'.                        00720001
           88 WS-NOT-EOF              VALUE 'N'.                        00730001
                                                                        00740001
       01  WS-END-PROC      PIC X.                                      00740137
           88 WS-EOP                 VALUE 'Y'.                         00740237
           88 WS-NOT-EOP             VALUE 'N'.                         00740337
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
                                                                        00920001
       01 WS-DATE-PREV.                                                 00921037
          03 WS-PREV-YEAR              PIC 9(04)      VALUE ZEROS.      00922037
          03 FILLER                    PIC X          VALUE '-'.        00923037
          03 WS-PREV-MONTH             PIC 9(02)      VALUE ZEROS.      00924037
          03 FILLER                    PIC X          VALUE '-'.        00925037
          03 WS-PREV-DAY               PIC 9(02)      VALUE ZEROS.      00926037
                                                                        00927037
       01 WS-DATE-VIS.                                                  00928037
          03 WS-DATE-VIS-YEAR          PIC 9999       VALUE ZEROS.      00929037
          03 FILLER                    PIC X          VALUE '-'.        00929137
          03 WS-DATE-VIS-MONTH         PIC 99         VALUE ZEROS.      00929237
          03 FILLER                    PIC X          VALUE '-'.        00929337
          03 WS-DATE-VIS-DAY           PIC 99         VALUE ZEROS.      00929437
                                                                        00929537
       01 WS-HOUR-VIS.                                                  00929637
          03 WS-VIS-HOUR               PIC 99         VALUE ZEROS.      00929737
          03 FILLER                    PIC X          VALUE '-'.        00929837
          03 WS-VIS-MIN                PIC 99         VALUE ZEROS.      00929937
          03 FILLER                    PIC X          VALUE '-'.        00930037
          03 WS-VIS-SEC                PIC 99         VALUE ZEROS.      00930137
                                                                        00979230
      ********************** LAYOUTS FILES  ****************************00990001
                                                                        01000001
SMR   * COPY TITULO2.                                                   01010037
SMR   * COPY CSVISIT.                                                   01030037
SMR   * COPY TITULO.                                                    01040037
                                                                        01050001
       01 WS-FILLED             PIC X(132) VALUE ALL '*'.               01051037
                                                                        01052037
       01 WS-TITLE-CENTRAL.                                             01053037
          03 FILLER             PIC X(02)  VALUE '* '.                  01054037
          03 WS-NAME-PGM        PIC X(12)  VALUE 'PGMXXXXX'.            01055037
          03 FILLER             PIC X(32)  VALUE SPACES.                01056037
          03 WS-NAME-LIS        PIC X(50)  VALUE SPACES.                01057037
          03 FILLER             PIC X(24)  VALUE SPACES.                01058037
          03 WS-TIT-DATE.                                               01059037
             05 WS-DAY          PIC 9(02)  VALUE ZEROS.                 01059137
             05 FILLER          PIC X      VALUE '-'.                   01059237
             05 WS-MONTH        PIC 9(02)  VALUE ZEROS.                 01059337
             05 FILLER          PIC X      VALUE '-'.                   01059437
             05 WS-YEAR         PIC 9(04)  VALUE ZEROS.                 01059537
          03 FILLER             PIC X(02)  VALUE ' *'.                  01059637
                                                                        01059737
       01 WS-TITLE-SECOND.                                              01059837
          03 FILLER             PIC X(118) VALUE '*'.                   01059937
          03 FILLER             PIC X(10)  VALUE 'PAGINA N° '.          01060037
          03 WS-NRO-PAGE        PIC 9(02)  VALUE ZEROS.                 01060137
          03 FILLER             PIC X(02)  VALUE ' *'.                  01060237
                                                                        01060337
      ********************* LAYOUT IMPRESION ***************************01061001
                                                                        01070001
       01 IMP-SUBTITLE.                                                 01071003
          03 FILLER          PIC X(12) VALUE ' ID CAJA    '.            01072034
          03 FILLER          PIC X(15) VALUE 'HRA.INGRESO    '.         01074034
          03 FILLER          PIC X(13) VALUE 'HRA.SALIDA   '.           01075034
          03 FILLER          PIC X(12) VALUE 'TIPDOC      '.            01076034
          03 FILLER          PIC X(13) VALUE 'NRODOC       '.           01077034
          03 FILLER          PIC X(09) VALUE 'TIT-AUT  '.               01078034
                                                                        01079034
       01 IMP-LINE.                                                     01079134
          03 IMP-LIN-ONE     PIC X(36) VALUE ALL '-'.                   01079234
          03 IMP-LI-TWO      PIC X(02) VALUE '><'.                      01079334
          03 IMP-LI-THREE    PIC X(36) VALUE ALL '-'.                   01079434
                                                                        01079513
       01 IMP-DETAIL.                                                   01079604
          03 FILLER              PIC X(03) VALUE '   '.                 01079734
          03 IMP-IDBOX           PIC ZZ9   VALUE ZEROS.                 01079820
          03 SEP01               PIC X(08) VALUE '        '.            01079934
          03 IMP-HOUR.                                                  01080703
             05 IMP-VIS-HOUR     PIC 9(02) VALUE ZEROS.                 01080803
             05 SEP05            PIC X     VALUE ':'.                   01080903
             05 IMP-VIS-MIN      PIC 9(02) VALUE ZEROS.                 01081003
             05 SEP06            PIC X     VALUE ':'.                   01081103
             05 IMP-VIS-SEC      PIC 9(02) VALUE ZEROS.                 01081203
          03 SEP07               PIC X(06) VALUE '      '.              01081334
          03 IMP-HRDEPART.                                              01081403
             05 IMP-DEP-HOUR     PIC 9(02) VALUE ZEROS.                 01081503
             05 SEP08            PIC X     VALUE ':'.                   01081603
             05 IMP-DEP-MIN      PIC 9(02) VALUE ZEROS.                 01081703
             05 SEP09            PIC X     VALUE ':'.                   01081803
             05 IMP-DEP-SEC      PIC 9(02) VALUE ZEROS.                 01081903
          03 SEP10               PIC X(06) VALUE '      '.              01082034
          03 IMP-TIPDOC          PIC X(02) VALUE ZEROS.                 01082103
          03 SEP11               PIC X(05) VALUE '     '.               01082234
          03 IMP-NRODOC          PIC 9(11) VALUE ZEROS.                 01082336
          03 SEP12               PIC X(03) VALUE '   '.                 01082434
          03 IMP-TITAUT          PIC X(10) VALUE SPACES.                01082534
                                                                        01082730
       01 WS-TITLE-DATE.                                                01082830
          03 FILLER             PIC X(02)  VALUE '* '.                  01082930
          03 FILLER             PIC X(08)  VALUE 'FECHA : '.            01083030
          03 WS-DATE-VISIT.                                             01084030
             05 WS-VIS-DAY      PIC 9(02)  VALUE ZEROS.                 01085030
             05 FILLER          PIC X      VALUE '/'.                   01086030
             05 WS-VIS-MONTH    PIC 9(02)  VALUE ZEROS.                 01087030
             05 FILLER          PIC X      VALUE '/'.                   01088030
             05 WS-VIS-YEAR     PIC 9(04)  VALUE ZEROS.                 01089030
                                                                        01090030
                                                                        01490001
       01 SUBTOTAL.                                                     01491003
          03 FILLER              PIC X(20)                              01492030
                                 VALUE '* SUBTOTAL VISITAS: '.          01493030
          03 WS-SUBTOT-VIS       PIC Z(04)9 VALUE ZEROS.                01500021
                                                                        01501003
       01 TOTAL.                                                        01502003
          03 FILLER              PIC X(20)  VALUE '* TOTAL VISITAS: '.  01503021
          03 WS-TOTAL-VIS        PIC Z(04)9 VALUE ZEROS.                01504020
                                                                        01505003
SMR   ******************************************************************01506037
SMR   * SQLCODES                                                       *01507037
SMR   ******************************************************************01508037
SMR    77  WS-SQLCODE          PIC +++999     USAGE DISPLAY VALUE ZEROS.01509037
SMR    77  NOT-FOUND           PIC S9(9)       COMP VALUE  +100.        01509137
                                                                        01509237
SMR   ******************************************************************01509337
SMR   * CONTROL STATUS CURSOR                                          *01509437
SMR   ******************************************************************01509537
                                                                        01509637
SMR    77  WS-STATUS-CURSOR      PIC X.                                 01509737
SMR        88  WS-SI-CURSOR                    VALUE 'V'.               01509837
SMR        88  WS-FIN-CURSOR                   VALUE 'F'.               01509937
                                                                        01510037
SMR   ******************************************************************01510137
SMR   *                                                                *01510237
SMR   * SQL EMBEBIDO - ACCESO A TABLAS DB2 - CURSOR                    *01510337
SMR   *                                                                *01510437
SMR   ******************************************************************01510537
                                                                        01510637
SMR         EXEC SQL                                                    01510737
SMR           INCLUDE SQLCA                                             01510837
SMR         END-EXEC.                                                   01510937
                                                                        01511037
SMR         EXEC SQL                                                    01511137
SMR           INCLUDE CSATENC                                           01511237
SMR         END-EXEC.                                                   01511337
                                                                        01511437
                                                                        01511537
SMR         EXEC SQL                                                    01511637
SMR           DECLARE CUR-VISIT CURSOR                                  01511737
SMR           FOR                                                       01511837
SMR           SELECT CS_TIP_DOC,                                        01511937
SMR                  CS_NRO_DOC,                                        01512037
SMR                  CS_NRO_CAJA,                                       01512137
SMR                  CS_FECHA_INGRESO,                                  01512237
SMR                  CS_HORA_INGRESO,                                   01512337
SMR                  CS_TIP_TITULARIDAD,                                01512437
SMR                  CS_HORA_SALIDA                                     01512537
                                                                        01512637
SMR                FROM ALU0054.CSATENC                                 01512737
SMR                ORDER BY                                             01512837
SMR                CS_FECHA_INGRESO ASC                                 01512937
                                                                        01513037
SMR         END-EXEC.                                                   01513137
                                                                        01513237
      ******************************************************************01514001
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
                   2000F-PROCESS UNTIL WS-EOF.                          01640001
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
           SET WS-NOT-EOF TO TRUE.                                      01860001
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
SMR   ******************************************************************01880337
SMR   * LEER ARCHIVO DE VISITA - NO SE LEE ALU0054.VISITAS.KSDS.VSAM   *01880437
SMR   ******************************************************************01880537
                                                                        01880602
SMR   *    PERFORM 2100I-READ-FILE THRU                                 01880737
SMR   *            2100F-READ-FILE                                      01880837
                                                                        01880902
                                                                        01881002
SMR   ******************************************************************01881137
SMR   * PRIMER FETCH TABLA DB2 ALU0054.CSATENC                         *01881237
SMR   ******************************************************************01881337
                                                                        01881437
SMR        PERFORM 2100I-FETCH-TABLE THRU                               01881537
SMR                2100F-FETCH-TABLE                                    01881637
                                                                        01881737
SMR   ******************************************************************01881837
SMR   * SI ES FIN DE ARCHIVO - ARCHIVO VACIO                           *01881937
SMR   ******************************************************************01882037
                                                                        01882102
SMR   *    IF WS-EOF                                                    01882237
                                                                        01882302
SMR   *       DISPLAY 'ARCHIVO DE ENTRADA VACIO'                        01882437
                                                                        01882502
                                                                        01882602
SMR   *    END-IF                                                       01882737
                                                                        01882802
                                                                        01882902
SMR   ******************************************************************01883037
SMR   * SI ES FIN DE TABLA - TABLA VACIA                               *01883137
SMR   ******************************************************************01883237
                                                                        01883337
SMR        IF WS-EOP                                                    01883437
                                                                        01883537
SMR           DISPLAY 'TABLA DE ENTRADA VACIA'                          01883637
                                                                        01883737
                                                                        01883837
SMR        END-IF                                                       01883937
                                                                        01884037
SMR   ******************************************************************01884137
SMR   * GUARDAR LA FECHA DEL PRIMER REGISTRO DE VISITA LEIDO         *  01884237
SMR   ******************************************************************01884337
                                                                        01884430
SMR   *         MOVE VI-FECHA-VIS  TO WS-DATE-PREV                      01884537
                                                                        01884609
SMR   *         MOVE WS-PREV-YEAR  TO WS-VIS-YEAR                       01884737
SMR   *         MOVE WS-PREV-MONTH TO WS-VIS-MONTH                      01884837
SMR   *         MOVE WS-PREV-DAY   TO WS-VIS-DAY                        01884937
                                                                        01885030
                                                                        01886030
SMR   ******************************************************************01886137
SMR   * GUARDAR LA FECHA DE LA PRIMER VISITA RECUPERADA                *01886237
SMR   ******************************************************************01886337
                                                                        01886437
SMR             MOVE AT-CS-FECHA-INGRESO  TO WS-DATE-PREV               01886537
                                                                        01886637
SMR             MOVE WS-PREV-YEAR  TO WS-VIS-YEAR                       01886737
SMR             MOVE WS-PREV-MONTH TO WS-VIS-MONTH                      01886837
SMR             MOVE WS-PREV-DAY   TO WS-VIS-DAY                        01886937
                                                                        01887030
                                                                        01887137
      ******************************************************************01887202
      * INFORMAR CABECERAS                                             *01887329
      ******************************************************************01887402
                                                                        01887502
                MOVE 'LISTADO POR FECHA DE VISITAS A CAJAS DE SEGURIDAD'01887633
                           TO WS-NAME-LIS.                              01887733
                                                                        01887802
                MOVE 'CSVISFEC' TO WS-NAME-PGM.                         01887937
                                                                        01888002
                                                                        01888102
      ******************************************************************01888202
      * IMPRIMIR CABECERAS                                             *01888313
      ******************************************************************01888402
                                                                        01888502
           PERFORM 6500I-PRINT-TITLE THRU                               01888603
                   6500F-PRINT-TITLE.                                   01888703
                                                                        01888802
           PERFORM 6550I-PRINT-TITLE THRU                               01888939
                   6550F-PRINT-TITLE.                                   01889039
                                                                        01889139
       1000F-BEGIN. EXIT.                                               01889202
      *----------------------------><----------------------------------*01889303
                                                                        01889402
                                                                        01889502
SMR   ******************************************************************01889637
SMR   * APERTURA DE LOS ARCHIVOS NECESARIOS PARA EL PROGRAMA           *01889737
SMR   ******************************************************************01889837
                                                                        01889902
SMR   ******************************************************************01890037
SMR   * APERTURA DE ARCHIVO DE SALIDA Y CURSOR DE VISITAS              *01890137
SMR   ******************************************************************01890237
                                                                        01890337
       1100I-OPEN-FILES.                                                01891002
                                                                        01900002
SMR   *    OPEN INPUT VISITA.                                           01910037
                                                                        01920001
SMR   *    IF WS-FS-VISIT IS NOT EQUAL '00'                             01930037
                                                                        01940001
SMR   *       DISPLAY 'ERROR EN OPEN VISITA= ' WS-FS-VISIT              01950037
SMR   *       MOVE 9999 TO RETURN-CODE                                  01960037
SMR   *       SET WS-EOF TO TRUE                                        01970037
                                                                        01980001
SMR   *    END-IF.                                                      01990037
                                                                        02000001
                                                                        02010001
           OPEN OUTPUT LISTADO.                                         02020001
                                                                        02030001
           IF WS-FS-LISTA IS NOT EQUAL '00'                             02040001
              DISPLAY 'ERROR EN OPEN LISTADO = ' WS-FS-LISTA            02050001
              MOVE 9999 TO RETURN-CODE                                  02060001
              SET WS-EOF TO TRUE                                        02070001
                                                                        02080001
           END-IF.                                                      02090001
                                                                        02100001
SMR        EXEC SQL                                                     02100137
SMR           OPEN CUR-VISIT                                            02100237
SMR        END-EXEC.                                                    02100337
                                                                        02100437
SMR        IF SQLCODE NOT EQUAL ZEROS                                   02100537
SMR           MOVE SQLCODE TO WS-SQLCODE                                02100637
SMR           DISPLAY 'ERROR OPEN CURSOR = ' WS-SQLCODE                 02100737
SMR           SET  WS-EOP TO TRUE                                       02100837
SMR        END-IF.                                                      02100937
                                                                        02101037
       1100F-OPEN-FILES. EXIT.                                          02101102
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
                                                                        02201639
              PERFORM 6550I-PRINT-TITLE THRU                            02201739
                      6550F-PRINT-TITLE                                 02201839
                                                                        02201903
           END-IF.                                                      02202003
                                                                        02202103
           ADD 1 TO WS-COUNT-LINE                                       02202204
                                                                        02202303
      *    WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1                 02202435
                                                                        02202503
SMR   *         IF VI-FECHA-VIS IS NOT EQUAL TO WS-DATE-PREV            02202637
                                                                        02202703
SMR             IF AT-CS-FECHA-INGRESO IS NOT EQUAL TO WS-DATE-PREV     02202837
                                                                        02202937
                   PERFORM 6600I-WRITE-SUBTOTAL THRU                    02203030
                           6600F-WRITE-SUBTOTAL                         02203130
                                                                        02203203
                   WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1         02203530
                                                                        02203603
SMR   *            MOVE VI-FECHA-VIS  TO WS-DATE-PREV                   02203737
SMR                MOVE AT-CS-FECHA-INGRESO  TO WS-DATE-PREV            02203837
                   MOVE WS-PREV-YEAR         TO WS-VIS-YEAR             02203937
                   MOVE WS-PREV-MONTH        TO WS-VIS-MONTH            02204037
                   MOVE WS-PREV-DAY          TO WS-VIS-DAY              02204137
                                                                        02204228
                   PERFORM 6550I-PRINT-TITLE THRU                       02204339
                           6550F-PRINT-TITLE                            02204439
                                                                        02204503
                   MOVE ZEROES TO WS-COUNT-VIS                          02204630
                                                                        02204703
                END-IF.                                                 02204830
                                                                        02204903
                                                                        02208430
           PERFORM 6700I-INFORM-DETAIL THRU                             02208503
                   6700F-INFORM-DETAIL                                  02208603
                                                                        02208703
           PERFORM 6800I-WRITE-DETAIL THRU                              02208803
                   6800F-WRITE-DETAIL                                   02208903
                                                                        02209003
           PERFORM 2100I-FETCH-TABLE THRU                               02209137
                   2100F-FETCH-TABLE.                                   02209237
                                                                        02209303
       2000F-PROCESS. EXIT.                                             02209402
      *-------------------------------><-------------------------------*02209503
                                                                        02209602
                                                                        02209702
SMR   ******************************************************************02209837
SMR   * LECTURA DEL ARCHIVO DE VISITA EN REGISTRO DE LA COPY CSVISIT   *02209937
SMR   ******************************************************************02210037
                                                                        02210102
SMR   *2100I-READ-FILE.                                                 02211037
                                                                        02213002
SMR   *    READ VISITA INTO REG-CAJA-VIS.                               02214037
                                                                        02214102
SMR   *    EVALUATE WS-FS-VISIT                                         02215037
                                                                        02215102
SMR   *    WHEN '00'                                                    02216037
                                                                        02217002
SMR   *         SET WS-READ TO TRUE                                     02218037
                                                                        02219002
SMR   *         CONTINUE                                                02219137
                                                                        02219202
SMR   *    WHEN '10'                                                    02219337
                                                                        02219402
SMR   *          PERFORM 3000I-LAST-REGISTER THRU                       02219537
SMR   *                  3000F-LAST-REGISTER                            02219637
                                                                        02220402
SMR   *         SET WS-EOF TO TRUE                                      02220537
                                                                        02220602
SMR   *    WHEN OTHER                                                   02220737
                                                                        02220802
SMR   *         DISPLAY '* ERROR EN LECTURA VISITA = ' WS-FS-VISIT      02220937
                                                                        02221002
SMR   *    END-EVALUATE.                                                02221137
                                                                        02221202
SMR   *2100F-READ-FILE. EXIT.                                           02222037
      *-------------------------------><-------------------------------*02222103
                                                                        02250002
SMR   ******************************************************************02260037
SMR   * FECTH  TABLA DB2 CSVISIT                                *       02270037
SMR   ******************************************************************02280037
                                                                        02290037
SMR    2100I-FETCH-TABLE.                                               02300037
                                                                        02301037
SMR         EXEC SQL                                                    02302037
SMR           FETCH  CUR-VISIT                                          02303037
SMR            INTO                                                     02304037
SMR                  :AT-CS-TIP-DOC,                                    02305037
SMR                  :AT-CS-NRO-DOC,                                    02306037
SMR                  :AT-CS-NRO-CAJA,                                   02307037
SMR                  :AT-CS-FECHA-INGRESO,                              02308037
SMR                  :AT-CS-HORA-INGRESO,                               02309037
SMR                  :AT-CS-TIP-TITULARIDAD,                            02309137
SMR                 :AT-CS-HORA-SALIDA                                  02309237
SMR         END-EXEC.                                                   02309337
                                                                        02309437
SMR        EVALUATE SQLCODE                                             02309537
                                                                        02309637
SMR        WHEN  ZEROS                                                  02309737
                                                                        02309837
SMR   *         SET WS-READ TO TRUE                                     02309937
                                                                        02310037
SMR             CONTINUE                                                02310137
                                                                        02310237
SMR        WHEN +100                                                    02310337
                                                                        02310437
SMR              PERFORM 3000I-LAST-ROW THRU                            02310537
SMR                      3000F-LAST-ROW                                 02310637
                                                                        02310737
SMR             SET WS-EOP TO TRUE                                      02310837
                                                                        02310937
SMR        WHEN OTHER                                                   02311037
                                                                        02311137
SMR             DISPLAY '* ERROR EN FETCH CSVISIT = ' WS-SQLCODE        02311237
                                                                        02311337
SMR        END-EVALUATE.                                                02311437
                                                                        02311537
SMR    2100F-FETCH-TABLE. EXIT.                                         02311637
SMR   *-------------------------------><-------------------------------*02311737
                                                                        02312002
                                                                        02320002
      ******************************************************************02320103
      * FINALIZA EJECUCION DEL PROGRAMA BATCH                          *02320203
      ******************************************************************02320303
                                                                        02320403
SMR   *3000I-LAST-REGISTER.                                             02320537
       3000I-LAST-ROW.                                                  02320637
                                                                        02320737
SMR   *    MOVE VI-FECHA-VIS  TO WS-DATE-PREV                           02321137
           MOVE AT-CS-FECHA-INGRESO  TO WS-DATE-PREV                    02321237
           MOVE WS-PREV-YEAR  TO WS-VIS-YEAR                            02321334
           MOVE WS-PREV-MONTH TO WS-VIS-MONTH                           02321434
           MOVE WS-PREV-DAY   TO WS-VIS-DAY                             02321534
                                                                        02321630
                                                                        02323430
           IF WS-COUNT-LINE GREATER THAN 64 THEN                        02323503
                                                                        02323603
              PERFORM 6550I-PRINT-TITLE THRU                            02323739
                      6550F-PRINT-TITLE                                 02323839
                                                                        02323903
              PERFORM 6600I-WRITE-SUBTOTAL THRU                         02324003
                      6600F-WRITE-SUBTOTAL                              02324103
                                                                        02324203
              PERFORM 6900I-WRITE-TOTAL THRU                            02324303
                      6900F-WRITE-TOTAL                                 02324404
                                                                        02324503
           ELSE                                                         02324603
                                                                        02324703
              PERFORM 6600I-WRITE-SUBTOTAL THRU                         02324803
                      6600F-WRITE-SUBTOTAL                              02324903
                                                                        02325003
              PERFORM 6900I-WRITE-TOTAL THRU                            02325103
                      6900F-WRITE-TOTAL                                 02325204
                                                                        02325303
           END-IF.                                                      02325403
                                                                        02325503
                                                                        02325603
           PERFORM 9999I-END THRU                                       02325703
                   9999F-END.                                           02325803
                                                                        02325903
           STOP RUN.                                                    02326003
                                                                        02326103
SMR   *3000F-LAST-REGISTER. EXIT.                                       02326237
       3000F-LAST-ROW. EXIT.                                            02326337
                                                                        02326437
      *-------------------------------><-------------------------------*02326503
                                                                        02326603
                                                                        02326703
                                                                        02326803
      ******************************************************************02326903
      * PARRAFO QUE IMPRIME LAS CABECERAS                              *02327003
      ******************************************************************02327103
                                                                        02327203
       6500I-PRINT-TITLE.                                               02327303
      *    COPY TITIMP5.                                                02327430
                                                                        02327530
           MOVE 5 TO WS-COUNT-LINE.                                     02327639
           MOVE WS-COUNT-PAGE TO WS-NRO-PAGE                            02327739
           ADD 1 TO WS-COUNT-PAGE.                                      02327839
                                                                        02327932
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02328433
                                                                        02328530
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02328633
              SET WS-EOF TO TRUE                                        02328730
                                                                        02328830
           ELSE                                                         02328930
                                                                        02329030
              WRITE REG-LISTA FROM WS-FILLED AFTER PAGE                 02329134
                                                                        02329230
           END-IF.                                                      02329330
                                                                        02329430
                                                                        02329530
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02329633
                                                                        02329730
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02329833
              SET WS-EOF TO TRUE                                        02329930
                                                                        02330030
           ELSE                                                         02330130
                                                                        02330230
              WRITE REG-LISTA FROM WS-TITLE-CENTRAL AFTER 1             02330334
                                                                        02330430
           END-IF.                                                      02330530
                                                                        02330630
                                                                        02330730
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02330833
                                                                        02330930
             DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA            02331030
              SET WS-EOF TO TRUE                                        02331130
                                                                        02331230
           ELSE                                                         02331330
                                                                        02331430
              WRITE REG-LISTA FROM WS-TITLE-SECOND AFTER 1              02331530
                                                                        02331630
           END-IF.                                                      02331730
                                                                        02331830
       6500F-PRINT-TITLE. EXIT.                                         02331939
      *-------------------------------><-------------------------------*02332039
                                                                        02332130
       6550I-PRINT-TITLE.                                               02332239
                                                                        02332339
           ADD 5 TO WS-COUNT-LINE.                                      02332539
           MOVE WS-COUNT-PAGE TO WS-NRO-PAGE                            02332639
            DISPLAY WS-COUNT-LINE                                       02332739
                                                                        02332839
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02332930
                                                                        02333030
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02333130
              SET WS-EOF TO TRUE                                        02333230
                                                                        02333330
           ELSE                                                         02333430
                                                                        02333530
                  WRITE REG-LISTA FROM WS-TITLE-DATE AFTER 1            02333630
                                                                        02334030
           END-IF.                                                      02334130
                                                                        02334230
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02334330
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02334430
              SET WS-EOF TO TRUE                                        02334530
           ELSE                                                         02334630
              WRITE REG-LISTA FROM WS-FILLED AFTER 1                    02334730
           END-IF.                                                      02334830
                                                                        02334930
                                                                        02335030
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02335130
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02335230
              SET WS-EOF TO TRUE                                        02335330
           ELSE                                                         02335430
              WRITE REG-LISTA FROM IMP-SUBTITLE AFTER 1                 02335534
           END-IF.                                                      02335630
                                                                        02335730
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02335834
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02335934
              SET WS-EOF TO TRUE                                        02336034
           ELSE                                                         02336134
              WRITE REG-LISTA FROM IMP-LINE AFTER 1                     02336234
           END-IF.                                                      02336334
           ADD 1 TO WS-COUNT-LINE.                                      02336439
                                                                        02336530
       6550F-PRINT-TITLE. EXIT.                                         02336639
      *-------------------------------><-------------------------------*02336739
                                                                        02336803
                                                                        02336903
                                                                        02337003
      ******************************************************************02337103
      * ESCRIBIR SUBTOTAL DE VISITAS EN LA FECHA                       *02337203
      ******************************************************************02337303
                                                                        02337403
       6600I-WRITE-SUBTOTAL.                                            02337503
                                                                        02337603
           MOVE WS-COUNT-VIS TO WS-SUBTOT-VIS                           02337703
                                                                        02337836
           WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1                 02337936
                                                                        02338003
           WRITE REG-LISTA FROM SUBTOTAL AFTER 2 LINES.                 02338134
                                                                        02338203
       6600F-WRITE-SUBTOTAL. EXIT.                                      02338303
      *-------------------------------><-------------------------------*02338403
                                                                        02338503
                                                                        02338603
                                                                        02338703
      ******************************************************************02338803
      * INFORMA LOS DETALLES DE LA VISITA A UNA CAJA DE SEGURIDAD      *02338903
      ******************************************************************02339003
                                                                        02339103
       6700I-INFORM-DETAIL.                                             02339203
                                                                        02339303
SMR   *    MOVE VI-TIP-DOC-VIS      TO IMP-TIPDOC                       02339437
SMR   *    MOVE VI-NRO-DOC-VIS      TO IMP-NRODOC                       02339537
SMR   *    MOVE VI-NRO-CAJA-VIS     TO IMP-IDBOX                        02339637
SMR        MOVE AT-CS-TIP-DOC       TO IMP-TIPDOC                       02339737
SMR        MOVE AT-CS-NRO-DOC       TO IMP-NRODOC                       02339837
SMR        MOVE AT-CS-NRO-CAJA      TO IMP-IDBOX                        02339937
SMR   *    MOVE VI-FECHA-VIS        TO WS-DATE-VIS                      02340038
SMR   *    MOVE WS-DATE-VIS-YEAR    TO IMP-VIS-YEAR                     02340138
SMR   *    MOVE WS-DATE-VIS-MONTH   TO IMP-VIS-MONTH                    02340238
SMR   *    MOVE WS-DATE-VIS-DAY     TO IMP-VIS-DAY                      02340338
SMR   *    MOVE VI-HORA-VIS         TO WS-HOUR-VIS                      02340437
SMR        MOVE AT-CS-HORA-INGRESO  TO WS-HOUR-VIS                      02340538
           MOVE WS-VIS-HOUR         TO IMP-VIS-HOUR                     02340603
           MOVE WS-VIS-MIN          TO IMP-VIS-MIN                      02340703
           MOVE WS-VIS-SEC          TO IMP-VIS-SEC                      02340803
                                                                        02340936
           EVALUATE AT-CS-TIP-TITULARIDAD                               02341037
                                                                        02341136
           WHEN 'T'                                                     02341236
                                                                        02341336
               MOVE 'TITULAR' TO IMP-TITAUT                             02341436
                                                                        02341536
           WHEN 'A'                                                     02341636
                                                                        02341736
               MOVE 'AUTORIZADO' TO IMP-TITAUT                          02341836
                                                                        02341936
           END-EVALUATE.                                                02342036
                                                                        02342136
SMR   *    MOVE VI-HORA-SALIDA      TO WS-HOUR-VIS                      02342537
           MOVE AT-CS-HORA-SALIDA   TO WS-HOUR-VIS                      02342637
           MOVE WS-VIS-HOUR         TO IMP-DEP-HOUR                     02342703
           MOVE WS-VIS-MIN          TO IMP-DEP-MIN                      02342803
           MOVE WS-VIS-SEC          TO IMP-DEP-SEC.                     02342903
                                                                        02343003
       6700F-INFORM-DETAIL. EXIT.                                       02343103
                                                                        02343203
      *-------------------------------><-------------------------------*02343303
                                                                        02343403
                                                                        02343503
                                                                        02343603
      ******************************************************************02343703
      * IMPRIMIR DETALLE DE LA VISITA A UNA CAJA DE SEGURIDAD          *02343803
      ******************************************************************02343903
                                                                        02344003
       6800I-WRITE-DETAIL.                                              02344103
                                                                        02344203
           IF WS-COUNT-LINE GREATER THAN 64 THEN                        02344303
                                                                        02344403
              PERFORM 6500I-PRINT-TITLE THRU                            02344503
                      6500F-PRINT-TITLE                                 02344603
              PERFORM 6550I-PRINT-TITLE THRU                            02344739
                      6550F-PRINT-TITLE                                 02344839
                                                                        02344903
           END-IF.                                                      02345003
                                                                        02345103
           WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1                 02345203
                                                                        02345303
           IF WS-FS-LISTA IS NOT EQUAL "00"                             02345403
              DISPLAY "ERROR EN WRITE LISTADO: "  WS-FS-LISTA           02345503
              SET WS-EOF TO TRUE                                        02345603
                                                                        02345703
           END-IF.                                                      02345803
                                                                        02345903
           ADD 1 TO WS-COUNT-LINE.                                      02346003
                                                                        02346103
           WRITE REG-LISTA FROM IMP-DETAIL AFTER 1                      02346203
           IF WS-FS-LISTA IS NOT EQUAL "00"                             02346303
              DISPLAY "ERROR EN WRITE LISTADO: "  WS-FS-LISTA           02346403
              SET WS-EOF TO TRUE                                        02346503
                                                                        02346603
           END-IF.                                                      02346703
                                                                        02346803
           ADD 1 TO WS-COUNT-LINE.                                      02346903
           ADD 1 TO WS-COUNT-VIS.                                       02347003
           ADD 1 TO WS-TOT-VIS.                                         02347103
                                                                        02347203
       6800F-WRITE-DETAIL. EXIT.                                        02347303
      *-------------------------------><-------------------------------*02347403
                                                                        02347503
                                                                        02347603
                                                                        02347703
      ******************************************************************02347803
      * ESCRIBIR TOTAL DE VISITAS                                      *02347903
      ******************************************************************02348003
                                                                        02348103
       6900I-WRITE-TOTAL.                                               02348203
                                                                        02348303
           MOVE WS-TOT-VIS TO WS-TOTAL-VIS                              02348403
                                                                        02348536
           WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1                 02348636
                                                                        02348703
           WRITE REG-LISTA FROM TOTAL AFTER 2 LINES.                    02348834
                                                                        02348903
       6900F-WRITE-TOTAL. EXIT.                                         02349003
      *-------------------------------><-------------------------------*02349103
                                                                        02349203
                                                                        02349303
                                                                        02350003
      ******************************************************************02360002
      * CIERRE DE LOS ARCHIVOS DEL PROGRAMA                            *02361002
      ******************************************************************02362002
                                                                        02363002
       9999I-END.                                                       02370003
                                                                        02380002
SMR   *     CLOSE VISITA.                                               02500037
                                                                        02510002
SMR   *     IF WS-FS-VISIT IS NOT EQUAL '00'                            02520037
SMR   *        DISPLAY 'ERROR EN CLOSE VISITA = ' WS-FS-VISIT           02530037
SMR   *        MOVE 9999 TO RETURN-CODE                                 02540037
SMR   *        SET WS-EOF TO TRUE                                       02550037
SMR   *     END-IF.                                                     02560037
                                                                        02570002
SMR         EXEC SQL CLOSE CUR-VISIT END-EXEC.                          02571037
                                                                        02572037
SMR           IF SQLCODE NOT EQUAL ZEROS                                02573037
SMR              MOVE SQLCODE TO WS-SQLCODE                             02574037
SMR   *          DISPLAY 'ERROR CLOSE CURSOR 1 = ' WS-SQLCODE           02575037
SMR           END-IF.                                                   02576037
                                                                        02580002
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

