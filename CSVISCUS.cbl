       IDENTIFICATION DIVISION.                                         00010001
SMR    PROGRAM-ID CSVISCUS.                                             00020045
       AUTHOR SMKRALJEVIC.                                              00030001
                                                                        00040001
      ******************************************************************00050001
      *  SISTEMA DE CAJAS DE SEGURIDAD                                 *00060001
      *                                                                *00070001
      *  PROGRAMA LISTADOR DE VISITAS A CAJAS DE SEGURIDAD             *00080001
      *  CORTE DE CONTROL POR CLIENTE DE CAJA DE SEGURIDAD             *00090041
SMR   *  CON SQL EMBEBIDO                                              *00100045
      *                                                                *00101045
      ******************************************************************00110001
SMR   *  FECHA || 26/12/2023                                           *00120045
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
SMR   * SE REEMPLAZA EL ARCHIVO ALU0054.CLIENTE.KSDS.VSAM POR           00230045
SMR   * LA TABLA DB2 ALU0054.CSCLIENT                                   00230145
                                                                        00230245
      * LAYOUT FILE PERSONA                                             00230337
SMR   *    COPY CFSELCLI.                                               00230445
                                                                        00230537
                                                                        00230637
SMR   * SE REEMPLAZA EL ARCHIVO ALU0054.VISITAS.KSDS.VSAM POR           00230745
SMR   * LA TABLA DB2 ALU0054.CSATENC                                    00230845
                                                                        00230945
      * LAYOUT FILE VISITAS                                             00231001
SMR   *    SELECT VISITA ASSIGN DDVISIT                                 00232045
SMR   *    ORGANIZATION IS INDEXED                                      00233045
SMR   *    ACCESS MODE IS SEQUENTIAL                                    00234045
SMR   *    RECORD KEY IS KEY-VISIT                                      00235045
SMR   *    ALTERNATE KEY KEY-VISIT-ALT WITHOUT DUPLICATES               00236045
SMR   *    FILE STATUS IS WS-FS-VISIT.                                  00237045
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
SMR   *FD CUSTOMER.                                                     00321045
SMR   *    COPY CFDFCLI.                                                00322045
                                                                        00323037
SMR   *FD VISITA.                                                       00330045
SMR   *01 REG-VISIT.                                                    00340045
SMR   *   03 FILLER              PIC X(13).                             00350045
SMR   *   03 KEY-VISIT.                                                 00360045
SMR   *      05 KEY-NROBOX-VIS   PIC 9(03).                             00370045
SMR   *      05 KEY-DATE-VIS     PIC 9(08).                             00380045
SMR   *      05 KEY-HOUR-VIS     PIC 9(06).                             00390045
SMR   *   03 FILLER              PIC X(50).                             00400045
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
       77 WS-FS-LISTA     PIC XX    VALUE SPACES.                       00591045
                                                                        00592045
      * NO SE CONTROLA EL FILE STATUS DE LOS ARCHIVOS REEMPLAZADOS      00593045
                                                                        00594045
SMR   *77 WS-FS-VISIT     PIC XX    VALUE SPACES.                       00600045
SMR   *77 WS-FS-CUST      PIC XX    VALUE SPACES.                       00690045
                                                                        00691039
      ********************** END READ **********************************00700001
       01  WS-END-PROC      PIC X.                                      00710045
           88 WS-EOP                  VALUE 'Y'.                        00720045
           88 WS-NOT-EOP             VALUE 'N'.                         00730045
                                                                        00740001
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
       01 WS-DOC-COMP.                                                  00920037
          03 WS-TYPE-COMP              PIC X(02)      VALUE SPACES.     00970037
          03 FILLER                    PIC X          VALUE ' '.        00970137
          03 WS-NUM-COMP               PIC 9(11)      VALUE ZEROS.      00970237
                                                                        00970337
       01 WS-DOC-PREV.                                                  00970437
          03 WS-TYPE-PREV              PIC X(02)      VALUE SPACES.     00970537
          03 FILLER                    PIC X          VALUE ' '.        00970637
          03 WS-NUM-PREV               PIC 9(11)      VALUE ZEROS.      00970737
                                                                        00970837
       01 WS-DATE-VIS.                                                  00970945
          03 WS-DATE-VIS-YEAR          PIC 9999           VALUE ZEROS.  00971045
          03 FILLER                    PIC X              VALUE '-'.    00971145
          03 WS-DATE-VIS-MONTH         PIC 99             VALUE ZEROS.  00971245
          03 FILLER                    PIC X              VALUE '-'.    00971345
          03 WS-DATE-VIS-DAY           PIC 99             VALUE ZEROS.  00971445
                                                                        00971545
       01 WS-HOUR-VIS.                                                  00971645
          03 WS-VIS-HOUR               PIC 99             VALUE ZEROS.  00971745
          03 FILLER                    PIC X              VALUE '-'.    00971845
          03 WS-VIS-MIN                PIC 99             VALUE ZEROS.  00971945
          03 FILLER                    PIC X              VALUE '-'.    00972045
          03 WS-VIS-SEC                PIC 99             VALUE ZEROS.  00972145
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
       01 WS-TITLE-DOC.                                                 01014036
          03 FILLER             PIC X(02)  VALUE '* '.                  01015030
          03 FILLER             PIC X(22)                               01016039
                     VALUE 'TIPO Y NRO DOCUMENTO: '.                    01016137
          03 WS-DOC.                                                    01017036
             05 WS-TYPE-DOC       PIC X(02)  VALUE SPACES.              01018039
             05 FILLER            PIC XX     VALUE SPACES.              01018139
             05 WS-NUM-DOC        PIC 9(11)  VALUE ZEROS.               01019039
          03 FILLER               PIC X(03) VALUE SPACES.               01019139
          03 FILLER               PIC X(19) VALUE 'NOMBRE Y APELLIDO: '.01019239
          03 WS-NAME-DOC          PIC X(50) VALUE SPACES.               01019339
                                                                        01019437
      * COPY TITULO2.                                                   01020030
SMR   * COPY CSVISIT.                                                   01030045
SMR   * COPY CSCLIEN.                                                   01040045
                                                                        01050001
SMR   ******************************************************************01051045
SMR   * SQLCODES                                                       *01052045
SMR   ******************************************************************01053045
SMR    77  WS-SQLCODE          PIC +++999     USAGE DISPLAY VALUE ZEROS.01054045
SMR    77  NOT-FOUND           PIC S9(9)       COMP VALUE  +100.        01055045
                                                                        01056045
SMR   ******************************************************************01057045
SMR   * CONTROL STATUS CURSOR                                          *01058045
SMR   ******************************************************************01059045
                                                                        01059145
SMR    77  WS-STATUS-CURSOR      PIC X.                                 01059245
SMR        88  WS-SI-CURSOR                    VALUE 'V'.               01059345
SMR        88  WS-FIN-CURSOR                   VALUE 'F'.               01059445
                                                                        01059545
SMR   ******************************************************************01059645
SMR   *                                                                *01059745
SMR   * SQL EMBEBIDO - ACCESO A TABLAS DB2 - CURSOR                    *01059845
SMR   *                                                                *01059945
SMR   ******************************************************************01060045
                                                                        01060145
SMR         EXEC SQL                                                    01060245
SMR           INCLUDE SQLCA                                             01060345
SMR         END-EXEC.                                                   01060445
                                                                        01060545
SMR         EXEC SQL                                                    01060645
SMR           INCLUDE CSATENC                                           01060750
SMR         END-EXEC.                                                   01060845
                                                                        01060945
SMR         EXEC SQL                                                    01061048
SMR           INCLUDE CSCLI                                             01061148
SMR         END-EXEC.                                                   01061248
                                                                        01061345
SMR         EXEC SQL                                                    01061449
SMR           INCLUDE CSOBSERV                                          01061549
SMR         END-EXEC.                                                   01061649
                                                                        01061749
SMR         EXEC SQL                                                    01061845
SMR           DECLARE CUR-VISIT CURSOR                                  01061945
SMR           FOR                                                       01062045
SMR           SELECT CS_TIP_DOC,                                        01062145
SMR                  CS_NRO_DOC,                                        01062245
SMR                  CS_NRO_CAJA,                                       01062345
SMR                  CS_FECHA_INGRESO,                                  01062445
SMR                  CS_HORA_INGRESO,                                   01062545
SMR                  CS_TIP_TITULARIDAD,                                01062645
SMR                  CS_HORA_SALIDA                                     01062745
                                                                        01062845
SMR                FROM ALU0054.CSATENC                                 01062945
SMR                ORDER BY                                             01063045
SMR                CS_TIP_DOC, CS_NRO_DOC  ASC                          01063145
                                                                        01063245
SMR         END-EXEC.                                                   01063345
                                                                        01063445
      ********************* LAYOUT IMPRESION ***************************01064001
                                                                        01070001
       01 IMP-SUBTITLE.                                                 01080034
          03 FILLER          PIC X(14) VALUE '  IDCAJA      '.          01090037
          03 FILLER          PIC X(11) VALUE 'FECHA      '.             01100037
          03 FILLER          PIC X(15) VALUE 'HRA.INGRESO    '.         01110037
          03 FILLER          PIC X(14) VALUE 'HRA.SALIDA    '.          01120037
          03 FILLER          PIC X(10) VALUE 'TIT-AUT   '.              01140037
                                                                        01150034
       01 IMP-LINE.                                                     01160034
          03 IMP-LIN-ONE     PIC X(33) VALUE ALL '-'.                   01170037
          03 IMP-LI-TWO      PIC X(02) VALUE '><'.                      01180034
          03 IMP-LI-THREE    PIC X(32) VALUE ALL '-'.                   01190037
                                                                        01200034
       01 IMP-DETAIL.                                                   01210034
          03 FILLER              PIC X(03) VALUE '   '.                 01220037
          03 IMP-IDBOX           PIC ZZ9   VALUE ZEROS.                 01221037
          03 SEP01               PIC X(05) VALUE '     '.               01222037
          03 IMP-DATE-VIS.                                              01230035
             05 IMP-VIS-DAY      PIC 9(02) VALUE ZEROS.                 01231035
             05 FILLER           PIC X     VALUE '-'.                   01232035
             05 IMP-VIS-MONTH    PIC 9(02) VALUE ZEROS.                 01233035
             05 FILLER           PIC X     VALUE '-'.                   01234035
             05 IMP-VIS-YEAR     PIC 9(04) VALUE ZEROS.                 01235035
          03 SEP02               PIC X(06)   VALUE '      '.            01236037
          03 IMP-HOUR.                                                  01250034
             05 IMP-VIS-HOUR     PIC 9(02) VALUE ZEROS.                 01260034
             05 SEP05            PIC X     VALUE ':'.                   01270034
             05 IMP-VIS-MIN      PIC 9(02) VALUE ZEROS.                 01280034
             05 SEP06            PIC X     VALUE ':'.                   01290034
             05 IMP-VIS-SEC      PIC 9(02) VALUE ZEROS.                 01300034
          03 SEP03               PIC X(06) VALUE '      '.              01310037
          03 IMP-HRDEPART.                                              01320034
             05 IMP-DEP-HOUR     PIC 9(02) VALUE ZEROS.                 01330034
             05 SEP08            PIC X     VALUE ':'.                   01340034
             05 IMP-DEP-MIN      PIC 9(02) VALUE ZEROS.                 01350034
             05 SEP09            PIC X     VALUE ':'.                   01360034
             05 IMP-DEP-SEC      PIC 9(02) VALUE ZEROS.                 01370034
          03 SEP10               PIC X(04) VALUE '    '.                01380037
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
                   2000F-PROCESS UNTIL WS-EOP.                          01640045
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
           SET WS-NOT-EOP TO TRUE.                                      01860045
                                                                        01861002
      ******************************************************************01870102
      * ABRIR ARCHIVOS                                                 *01870202
      ******************************************************************01870302
                                                                        01870402
           PERFORM 1100I-OPEN-FILES THRU                                01871045
                   1100F-OPEN-FILES                                     01880045
                                                                        01880102
                                                                        01880402
      ******************************************************************01880502
      * LEER ARCHIVO DE VISITA  - ACCEDER A LA TABLA DB2               *01880645
      ******************************************************************01880702
                                                                        01880802
SMR   *    PERFORM 2100I-READ-FILE THRU                                 01880945
SMR   *            2100F-READ-FILE                                      01881045
                                                                        01881102
SMR        PERFORM 2100I-FETCH-TABLE THRU                               01881245
SMR                2100F-FETCH-TABLE                                    01881345
                                                                        01881402
      ******************************************************************01881502
      * SI ES FIN DE ARCHIVO - ARCHIVO VACIO  - TABLA VACIA            *01881645
      ******************************************************************01881702
                                                                        01881802
           IF WS-EOP                                                    01881945
                                                                        01882002
SMR   *       DISPLAY 'ARCHIVO DE ENTRADA VACIO'                        01882145
              DISPLAY 'TABLA VACIA'                                     01882245
                                                                        01882302
           END-IF                                                       01882402
                                                                        01882502
                                                                        01882602
SMR   ******************************************************************01882746
SMR   *  GUARDAR DOC DEL PRIMER REGISTRO DE VISITA LEIDO               *01882846
SMR   ******************************************************************01882946
                                                                        01883046
SMR   *    MOVE VI-TIP-DOC-VIS  TO WS-TYPE-PREV                         01883146
SMR   *                            WS-TYPE-COMP                         01883246
SMR   *    DISPLAY WS-TYPE-PREV  WS-TYPE-COMP                           01883346
SMR   *    MOVE VI-NRO-DOC-VIS  TO WS-NUM-PREV                          01883446
SMR   *                            WS-NUM-COMP                          01883546
SMR   *     DISPLAY WS-NUM-PREV  WS-NUM-COMP                            01883646
SMR   *    MOVE WS-NUM-PREV     TO WS-NUM-DOC                           01883746
                                                                        01883846
SMR   *    MOVE WS-TYPE-PREV    TO WS-TYPE-DOC                          01883946
                                                                        01884046
SMR   *    PERFORM 7000I-SEARCH-CUST THRU                               01884146
SMR   *            7000F-SEARCH-CUST                                    01884246
                                                                        01884346
SMR   ******************************************************************01884447
SMR   *  GUARDAR DOC DE LA PRIMERA FILA RECUPERADA DE LA TABLA         *01884547
SMR   ******************************************************************01884647
                                                                        01884702
SMR        MOVE AT-CS-TIP-DOC  TO WS-TYPE-PREV                          01884847
SMR   *                            WS-TYPE-COMP                         01884951
SMR        DISPLAY WS-TYPE-PREV  WS-TYPE-COMP                           01885047
SMR        MOVE AT-CS-NRO-DOC   TO WS-NUM-PREV                          01885147
      *                            WS-NUM-COMP                          01885251
SMR         DISPLAY WS-NUM-PREV  WS-NUM-COMP                            01885347
SMR        MOVE WS-NUM-PREV     TO WS-NUM-DOC                           01885451
                                                                        01885538
SMR        MOVE WS-TYPE-PREV    TO WS-TYPE-DOC                          01885651
                                                                        01885738
SMR        PERFORM 7000I-SEARCH-CUST THRU                               01885851
SMR                7000F-SEARCH-CUST                                    01885951
                                                                        01886037
      ******************************************************************01886102
      * INFORMAR CABECERAS                                             *01886229
      ******************************************************************01886302
                                                                        01886402
           MOVE 'LISTADO DE VISITAS POR TIPO Y NRO DOCUMENTO'           01886537
                           TO WS-NAME-LIS.                              01886602
                                                                        01886702
SMR   *    MOVE 'PGMSCS06' TO WS-NAME-PGM.                              01886846
           MOVE 'CSVISCUS' TO WS-NAME-PGM.                              01886946
                                                                        01887002
                                                                        01887102
      ******************************************************************01887202
      * IMPRIMIR CABECERAS                                             *01887313
      ******************************************************************01887402
                                                                        01887502
           PERFORM 6500I-PRINT-TITLE THRU                               01887603
                   6500F-PRINT-TITLE.                                   01887703
                                                                        01887802
           PERFORM 6550I-PRINT-TITLE THRU                               01887952
                   6550F-PRINT-TITLE.                                   01888052
                                                                        01888152
       1000F-BEGIN. EXIT.                                               01888202
      *----------------------------><----------------------------------*01888303
                                                                        01888402
                                                                        01888502
SMR   ******************************************************************01888646
SMR   * APERTURA DE LOS ARCHIVOS NECESARIOS PARA EL PROGRAMA           *01888746
SMR   ******************************************************************01888846
                                                                        01888902
       1100I-OPEN-FILES.                                                01889044
                                                                        01890002
SMR   *    OPEN INPUT VISITA.                                           01910046
                                                                        01920001
SMR   *    IF WS-FS-VISIT IS NOT EQUAL '00'                             01930046
                                                                        01940001
SMR   *       DISPLAY 'ERROR EN OPEN VISITA= ' WS-FS-VISIT              01950046
SMR   *       MOVE 9999 TO RETURN-CODE                                  01960046
SMR   *       SET WS-EOP TO TRUE                                        01970046
                                                                        01980001
SMR   *    END-IF.                                                      01990046
                                                                        02000001
                                                                        02010001
SMR   *    OPEN INPUT CUSTOMER.                                         02011046
                                                                        02012037
SMR   *    IF WS-FS-CUST IS NOT EQUAL '00'                              02013046
                                                                        02014037
SMR   *       DISPLAY 'ERROR EN OPEN PERSONA= ' WS-FS-CUST              02015046
SMR   *       MOVE 9999 TO RETURN-CODE                                  02016046
SMR   *       SET WS-EOP TO TRUE                                        02017046
                                                                        02018037
SMR   *    END-IF.                                                      02019046
                                                                        02019137
SMR   ******************************************************************02019246
SMR   * APERTURA DE ARCHIVO DE SALIDA Y CURSOR DE VISITAS              *02019346
SMR   ******************************************************************02019446
                                                                        02019537
           OPEN OUTPUT LISTADO.                                         02020001
                                                                        02030001
           IF WS-FS-LISTA IS NOT EQUAL '00'                             02040001
              DISPLAY 'ERROR EN OPEN LISTADO = ' WS-FS-LISTA            02050001
              MOVE 9999 TO RETURN-CODE                                  02060001
              SET WS-EOP TO TRUE                                        02070045
                                                                        02080001
           END-IF.                                                      02090001
                                                                        02100001
SMR        EXEC SQL                                                     02100146
SMR           OPEN CUR-VISIT                                            02100246
SMR        END-EXEC.                                                    02100346
                                                                        02100446
SMR        IF SQLCODE NOT EQUAL ZEROS                                   02100546
SMR           MOVE SQLCODE TO WS-SQLCODE                                02100646
SMR           DISPLAY 'ERROR OPEN CURSOR = ' WS-SQLCODE                 02100746
SMR           SET  WS-EOP TO TRUE                                       02100846
SMR        END-IF.                                                      02100946
                                                                        02101046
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
           MOVE AT-CS-TIP-DOC  TO  WS-TYPE-COMP                         02201051
           MOVE AT-CS-NRO-DOC  TO  WS-NUM-COMP                          02201151
                                                                        02201251
           IF WS-COUNT-LINE GREATER THAN 64 THEN                        02201303
                                                                        02201403
              PERFORM 6500I-PRINT-TITLE THRU                            02201503
                      6500F-PRINT-TITLE                                 02201603
              PERFORM 6550I-PRINT-TITLE THRU                            02201754
                      6550F-PRINT-TITLE                                 02201854
           END-IF.                                                      02201903
                                                                        02202003
           ADD 1 TO WS-COUNT-LINE                                       02202104
                                                                        02202203
           WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1                 02202303
                                                                        02202403
           IF WS-DOC-COMP IS NOT EQUAL TO WS-DOC-PREV                   02202539
                                                                        02202603
              PERFORM 6600I-WRITE-SUBTOTAL THRU                         02202703
                      6600F-WRITE-SUBTOTAL                              02202803
                                                                        02202903
                                                                        02203003
              WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1              02203103
                                                                        02203203
              MOVE AT-CS-TIP-DOC  TO WS-TYPE-PREV                       02203347
                                   WS-TYPE-COMP                         02203439
                                                                        02203539
              MOVE AT-CS-NRO-DOC   TO WS-NUM-PREV                       02203647
                                   WS-NUM-COMP                          02203739
                                                                        02203839
              MOVE WS-NUM-PREV     TO WS-NUM-DOC                        02203939
                                                                        02204039
              MOVE WS-TYPE-PREV    TO WS-TYPE-DOC                       02204139
                                                                        02204239
              PERFORM 7000I-SEARCH-CUST THRU                            02204339
                      7000F-SEARCH-CUST                                 02204439
                                                                        02204628
              PERFORM 6550I-PRINT-TITLE THRU                            02204751
                      6550F-PRINT-TITLE                                 02204851
                                                                        02204903
              MOVE ZEROES TO WS-COUNT-VIS                               02205016
                                                                        02205103
           END-IF.                                                      02205203
                                                                        02205303
                                                                        02205424
           PERFORM 6700I-INFORM-DETAIL THRU                             02205503
                   6700F-INFORM-DETAIL                                  02205603
                                                                        02205703
           PERFORM 6800I-WRITE-DETAIL THRU                              02205803
                   6800F-WRITE-DETAIL                                   02205903
                                                                        02206003
SMR   *    PERFORM 2100I-READ-FILE THRU                                 02206148
SMR   *            2100F-READ-FILE.                                     02206248
                                                                        02206303
SMR        PERFORM 2100I-FETCH-TABLE THRU                               02206448
SMR                2100F-FETCH-TABLE.                                   02206548
                                                                        02206648
       2000F-PROCESS. EXIT.                                             02206702
      *-------------------------------><-------------------------------*02206803
                                                                        02206902
                                                                        02207002
SMR   ******************************************************************02207147
SMR   * LECTURA DEL ARCHIVO DE VISITA EN REGISTRO DE LA COPY CSVISIT   *02207247
SMR   ******************************************************************02207347
                                                                        02208002
SMR   *2100I-READ-FILE.                                                 02210047
                                                                        02213002
SMR   *    READ VISITA INTO REG-CAJA-VIS.                               02214047
                                                                        02214102
SMR   *    EVALUATE WS-FS-VISIT                                         02215047
                                                                        02215102
SMR   *    WHEN '00'                                                    02216047
                                                                        02217002
SMR   *         SET WS-READ TO TRUE                                     02218047
                                                                        02219002
SMR   *         CONTINUE                                                02219147
                                                                        02219202
SMR   *    WHEN '10'                                                    02219347
                                                                        02219402
SMR   *          PERFORM 3000I-LAST-REGISTER THRU                       02219547
SMR   *                  3000F-LAST-REGISTER                            02219647
                                                                        02220202
SMR   *         SET WS-EOP TO TRUE                                      02220547
                                                                        02220602
SMR   *    WHEN OTHER                                                   02220747
                                                                        02220802
SMR   *         DISPLAY '* ERROR EN LECTURA VISITA = ' WS-FS-VISIT      02220947
                                                                        02221002
SMR   *    END-EVALUATE.                                                02221147
                                                                        02221202
SMR   *2100F-READ-FILE. EXIT.                                           02222047
      *-------------------------------><-------------------------------*02222103
                                                                        02250002
SMR   ******************************************************************02260047
SMR   * FETCH TABLA DB2 CSVISIT                                        *02270047
SMR   ******************************************************************02280047
                                                                        02290047
SMR    2100I-FETCH-TABLE.                                               02300047
                                                                        02301047
SMR         EXEC SQL                                                    02302047
SMR           FETCH  CUR-VISIT                                          02303047
SMR            INTO                                                     02304047
SMR                  :AT-CS-TIP-DOC,                                    02305047
SMR                  :AT-CS-NRO-DOC,                                    02306047
SMR                  :AT-CS-NRO-CAJA,                                   02307047
SMR                  :AT-CS-FECHA-INGRESO,                              02308047
SMR                  :AT-CS-HORA-INGRESO,                               02309047
SMR                  :AT-CS-TIP-TITULARIDAD,                            02309147
SMR                  :AT-CS-HORA-SALIDA                                 02309247
SMR         END-EXEC.                                                   02309347
                                                                        02309447
SMR        EVALUATE SQLCODE                                             02309547
                                                                        02309647
SMR        WHEN ZEROS                                                   02309747
                                                                        02309847
SMR   *         SET WS-READ TO TRUE                                     02309947
                                                                        02310047
SMR             CONTINUE                                                02310147
                                                                        02310247
SMR        WHEN +100                                                    02310347
                                                                        02310447
SMR              PERFORM 3000I-LAST-ROW THRU                            02310547
SMR                      3000F-LAST-ROW                                 02310647
                                                                        02310747
SMR             SET WS-EOP TO TRUE                                      02310847
                                                                        02310947
SMR        WHEN OTHER                                                   02311047
                                                                        02311147
SMR             DISPLAY '* ERROR EN FETCH CSVISIT = ' WS-SQLCODE        02311247
                                                                        02311347
SMR        END-EVALUATE.                                                02311447
                                                                        02311547
SMR    2100F-FETCH-TABLE. EXIT.                                         02311647
      *-------------------------------><-------------------------------*02311747
                                                                        02312002
                                                                        02320002
      ******************************************************************02320103
      * FINALIZA EJECUCION DEL PROGRAMA BATCH                          *02320203
      ******************************************************************02320303
                                                                        02320403
                                                                        02320539
SMR   *3000I-LAST-REGISTER.                                             02320647
                                                                        02320703
                                                                        02320847
SMR   *     MOVE VI-TIP-DOC-VIS  TO WS-TYPE-PREV                        02320947
SMR   *                          WS-TYPE-COMP                           02321047
                                                                        02321139
SMR   *     MOVE VI-NRO-DOC-VIS  TO WS-NUM-PREV                         02321247
SMR   *                             WS-NUM-COMP                         02321347
                                                                        02321447
SMR   *     MOVE WS-NUM-PREV     TO WS-NUM-DOC                          02321547
                                                                        02321639
SMR   *     MOVE WS-TYPE-PREV    TO WS-TYPE-DOC                         02321747
                                                                        02321847
SMR   *     PERFORM 7000I-SEARCH-CUST THRU                              02321947
SMR   *             7000F-SEARCH-CUST                                   02322047
                                                                        02322147
                                                                        02322415
SMR   *    IF WS-COUNT-LINE GREATER THAN 64 THEN                        02322547
                                                                        02322603
SMR   *       PERFORM 6500I-PRINT-TITLE THRU                            02322747
SMR   *               6500F-PRINT-TITLE                                 02322847
                                                                        02322903
SMR   *       PERFORM 6600I-WRITE-SUBTOTAL THRU                         02323047
SMR   *               6600F-WRITE-SUBTOTAL                              02323147
                                                                        02323203
SMR   *       PERFORM 6900I-WRITE-TOTAL THRU                            02323347
SMR   *               6900F-WRITE-TOTAL                                 02323447
                                                                        02323503
SMR   *    ELSE                                                         02323647
                                                                        02323703
SMR   *       PERFORM 6600I-WRITE-SUBTOTAL THRU                         02323847
SMR   *               6600F-WRITE-SUBTOTAL                              02323947
                                                                        02324003
SMR   *       PERFORM 6900I-WRITE-TOTAL THRU                            02324147
SMR   *               6900F-WRITE-TOTAL                                 02324247
                                                                        02324303
SMR   *    END-IF.                                                      02324447
                                                                        02324503
                                                                        02324603
SMR   *    PERFORM 9999I-END THRU                                       02324747
SMR   *            9999F-END.                                           02324847
                                                                        02324903
SMR   *    STOP RUN.                                                    02325047
                                                                        02325103
SMR   *3000F-LAST-REGISTER. EXIT.                                       02325247
      *-------------------------------><-------------------------------*02325303
                                                                        02325403
SMR    3000I-LAST-ROW.                                                  02325547
                                                                        02325647
SMR        MOVE AT-CS-TIP-DOC  TO WS-TYPE-PREV                          02325748
SMR                               WS-TYPE-COMP                          02325847
           MOVE AT-CS-NRO-DOC  TO WS-NUM-PREV                           02325948
                                  WS-NUM-COMP                           02326047
                                                                        02326147
SMR        MOVE WS-NUM-PREV     TO WS-NUM-DOC                           02326248
                                                                        02326347
SMR        MOVE WS-TYPE-PREV    TO WS-TYPE-DOC                          02326448
                                                                        02326547
SMR        IF WS-COUNT-LINE GREATER THAN 64 THEN                        02326647
                                                                        02326747
SMR           PERFORM 6550I-PRINT-TITLE THRU                            02326851
SMR                   6550F-PRINT-TITLE                                 02326951
                                                                        02327047
SMR           PERFORM 6600I-WRITE-SUBTOTAL THRU                         02327147
SMR                   6600F-WRITE-SUBTOTAL                              02327247
                                                                        02327347
SMR           PERFORM 6900I-WRITE-TOTAL THRU                            02327447
SMR                   6900F-WRITE-TOTAL                                 02327547
                                                                        02327647
SMR        ELSE                                                         02327747
                                                                        02327847
SMR           PERFORM 6600I-WRITE-SUBTOTAL THRU                         02327947
SMR                   6600F-WRITE-SUBTOTAL                              02328047
                                                                        02328147
SMR           PERFORM 6900I-WRITE-TOTAL THRU                            02328247
SMR                   6900F-WRITE-TOTAL                                 02328347
                                                                        02328447
SMR        END-IF.                                                      02328547
                                                                        02328647
                                                                        02328747
SMR        PERFORM 9999I-END THRU                                       02328847
SMR                9999F-END.                                           02328947
                                                                        02329047
SMR        STOP RUN.                                                    02329147
                                                                        02329247
SMR    3000F-LAST-ROW. EXIT.                                            02329347
                                                                        02329403
                                                                        02329503
      ******************************************************************02329603
      * PARRAFO QUE IMPRIME LAS CABECERAS                              *02329703
      ******************************************************************02329803
                                                                        02329903
       6500I-PRINT-TITLE.                                               02330003
      *    COPY TITIMP5.                                                02330135
           MOVE 5 TO WS-COUNT-LINE.                                     02330254
           MOVE WS-COUNT-PAGE TO WS-NRO-PAGE                            02330335
           ADD 1 TO WS-COUNT-PAGE.                                      02330454
                                                                        02330535
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02330635
                                                                        02330735
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02330835
              SET WS-EOP TO TRUE                                        02330945
                                                                        02331035
           ELSE                                                         02331135
                                                                        02331235
              WRITE REG-LISTA FROM WS-FILLED AFTER PAGE                 02331335
                                                                        02331435
           END-IF.                                                      02331535
                                                                        02331635
                                                                        02331735
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02331835
                                                                        02331935
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02332035
              SET WS-EOP TO TRUE                                        02332145
                                                                        02332235
           ELSE                                                         02332335
                                                                        02332435
              WRITE REG-LISTA FROM WS-TITLE-CENTRAL AFTER 1             02332535
                                                                        02332635
           END-IF.                                                      02332735
                                                                        02332835
                                                                        02332935
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02333035
                                                                        02333135
             DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA            02333235
              SET WS-EOP TO TRUE                                        02333345
                                                                        02333435
           ELSE                                                         02333535
                                                                        02333635
              WRITE REG-LISTA FROM WS-TITLE-SECOND AFTER 1              02333735
                                                                        02333835
           END-IF.                                                      02333935
                                                                        02334052
                                                                        02334235
       6500F-PRINT-TITLE. EXIT.                                         02334352
      *-------------------------------><-------------------------------*02334452
                                                                        02334552
       6550I-PRINT-TITLE.                                               02334652
                                                                        02334752
           ADD 5 TO WS-COUNT-LINE.                                      02334854
           MOVE WS-COUNT-PAGE TO WS-NRO-PAGE                            02334952
            DISPLAY WS-COUNT-LINE                                       02335054
                                                                        02335652
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02335735
                                                                        02335835
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02335935
              SET WS-EOP TO TRUE                                        02336045
                                                                        02336135
            ELSE                                                        02336251
                                                                        02336335
                  WRITE REG-LISTA FROM WS-TITLE-DOC AFTER 1             02336451
                                                                        02336535
           END-IF.                                                      02336635
                                                                        02336735
                                                                        02336952
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02337035
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02337135
              SET WS-EOP TO TRUE                                        02337245
           ELSE                                                         02337335
              WRITE REG-LISTA FROM WS-FILLED AFTER 1                    02337435
           END-IF.                                                      02337535
                                                                        02337635
                                                                        02337735
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02337835
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02337935
              SET WS-EOP TO TRUE                                        02338045
           ELSE                                                         02338135
              WRITE REG-LISTA FROM IMP-SUBTITLE AFTER 1                 02338235
           END-IF.                                                      02338335
                                                                        02338435
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          02338535
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           02338635
              SET WS-EOP TO TRUE                                        02338745
           ELSE                                                         02338835
              WRITE REG-LISTA FROM IMP-LINE AFTER 1                     02338935
           END-IF.                                                      02339035
                                                                        02339139
           ADD 1 TO WS-COUNT-LINE .                                     02339254
                                                                        02339354
       6550F-PRINT-TITLE. EXIT.                                         02339452
      *-------------------------------><-------------------------------*02339552
                                                                        02339603
                                                                        02339703
      ******************************************************************02339803
      * ESCRIBIR SUBTOTAL DE VISITAS EN LA FECHA                       *02339903
      ******************************************************************02340003
                                                                        02340103
       6600I-WRITE-SUBTOTAL.                                            02340203
                                                                        02340303
           MOVE WS-COUNT-VIS TO WS-SUBTOT-VIS                           02340403
                                                                        02340535
           WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1                 02340635
                                                                        02340703
           WRITE REG-LISTA FROM SUBTOTAL AFTER ADVANCING 2 LINES.       02340804
                                                                        02340903
       6600F-WRITE-SUBTOTAL. EXIT.                                      02341003
      *-------------------------------><-------------------------------*02341103
                                                                        02341203
                                                                        02341303
                                                                        02341403
      ******************************************************************02341503
      * INFORMA LOS DETALLES DE LA VISITA A UNA CAJA DE SEGURIDAD      *02341603
      ******************************************************************02341703
                                                                        02341803
       6700I-INFORM-DETAIL.                                             02341903
                                                                        02342003
      *    MOVE VI-TIP-DOC-VIS      TO IMP-TIPDOC                       02342139
      *    MOVE VI-NRO-DOC-VIS      TO IMP-NRODOC                       02342239
SMR        MOVE AT-CS-NRO-CAJA      TO IMP-IDBOX                        02342347
SMR        MOVE AT-CS-FECHA-INGRESO TO WS-DATE-VIS                      02342447
           MOVE WS-DATE-VIS-YEAR    TO IMP-VIS-YEAR                     02342512
           MOVE WS-DATE-VIS-MONTH   TO IMP-VIS-MONTH                    02342612
           MOVE WS-DATE-VIS-DAY     TO IMP-VIS-DAY                      02342712
SMR        MOVE AT-CS-HORA-INGRESO  TO WS-HOUR-VIS                      02342847
           MOVE WS-VIS-HOUR         TO IMP-VIS-HOUR                     02342903
           MOVE WS-VIS-MIN          TO IMP-VIS-MIN                      02343003
           MOVE WS-VIS-SEC          TO IMP-VIS-SEC                      02343103
                                                                        02343235
SMR        EVALUATE AT-CS-TIP-TITULARIDAD                               02343347
                                                                        02343435
           WHEN 'T'                                                     02343535
                                                                        02343635
               MOVE 'TITULAR' TO IMP-TITAUT                             02343735
                                                                        02343835
           WHEN 'A'                                                     02343935
                                                                        02344035
               MOVE 'AUTORIZADO' TO IMP-TITAUT                          02344135
                                                                        02344235
           END-EVALUATE.                                                02344335
                                                                        02344435
SMR        MOVE AT-CS-HORA-SALIDA   TO WS-HOUR-VIS                      02344547
           MOVE WS-VIS-HOUR         TO IMP-DEP-HOUR                     02344603
           MOVE WS-VIS-MIN          TO IMP-DEP-MIN                      02344703
           MOVE WS-VIS-SEC          TO IMP-DEP-SEC.                     02344803
                                                                        02344903
       6700F-INFORM-DETAIL. EXIT.                                       02345003
                                                                        02345103
      *-------------------------------><-------------------------------*02345203
                                                                        02345303
                                                                        02345403
                                                                        02345503
      ******************************************************************02345603
      * IMPRIMIR DETALLE DE LA VISITA A UNA CAJA DE SEGURIDAD          *02345703
      ******************************************************************02345803
                                                                        02345903
       6800I-WRITE-DETAIL.                                              02346003
                                                                        02346103
           IF WS-COUNT-LINE GREATER THAN 64 THEN                        02346203
                                                                        02346303
              PERFORM 6500I-PRINT-TITLE THRU                            02346403
                      6500F-PRINT-TITLE                                 02346503
                                                                        02346603
              PERFORM 6550I-PRINT-TITLE THRU                            02346754
                      6550F-PRINT-TITLE                                 02346854
           END-IF.                                                      02346903
                                                                        02347003
           WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1                 02347103
                                                                        02347203
           IF WS-FS-LISTA IS NOT EQUAL "00"                             02347303
              DISPLAY "ERROR EN WRITE LISTADO: "  WS-FS-LISTA           02347403
              SET WS-EOP TO TRUE                                        02347545
                                                                        02347603
           END-IF.                                                      02347703
                                                                        02347803
           ADD 1 TO WS-COUNT-LINE.                                      02347903
                                                                        02348003
           WRITE REG-LISTA FROM IMP-DETAIL AFTER 1                      02348103
           IF WS-FS-LISTA IS NOT EQUAL "00"                             02348203
              DISPLAY "ERROR EN WRITE LISTADO: "  WS-FS-LISTA           02348303
              SET WS-EOP TO TRUE                                        02348445
                                                                        02348503
           END-IF.                                                      02348603
                                                                        02348703
           ADD 1 TO WS-COUNT-LINE.                                      02348803
           ADD 1 TO WS-COUNT-VIS.                                       02348903
           ADD 1 TO WS-TOT-VIS.                                         02349003
                                                                        02349103
       6800F-WRITE-DETAIL. EXIT.                                        02349203
      *-------------------------------><-------------------------------*02349303
                                                                        02349403
                                                                        02349503
                                                                        02349603
      ******************************************************************02349703
      * ESCRIBIR TOTAL DE VISITAS                                      *02349803
      ******************************************************************02349903
                                                                        02350003
       6900I-WRITE-TOTAL.                                               02350103
                                                                        02350203
           MOVE WS-TOT-VIS TO WS-TOTAL-VIS                              02350303
                                                                        02350435
           WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1                 02350535
                                                                        02350603
           WRITE REG-LISTA FROM TOTAL AFTER ADVANCING 2 LINES.          02350704
                                                                        02350803
       6900F-WRITE-TOTAL. EXIT.                                         02350903
      *-------------------------------><-------------------------------*02351003
                                                                        02351103
                                                                        02351203
                                                                        02351303
SMR   ******************************************************************02351447
SMR   * BUSCAR CLIENTE EN ARCHIVO PERSONA                              *02352047
SMR   ******************************************************************02353047
                                                                        02354038
       7000I-SEARCH-CUST.                                               02355048
                                                                        02356038
SMR   *    MOVE WS-TYPE-PREV TO KEY-TIPDOC                              02357047
SMR   *    MOVE WS-NUM-PREV  TO KEY-NRODOC                              02358047
                                                                        02359038
      * LECTURA ARCHIVO PERSONA CON COPY CSCLIEN                        02359138
                                                                        02359238
SMR   *    READ CUSTOMER INTO REG-CLIENTE                               02359347
SMR   *        KEY IS KEY-CLI                                           02359447
                                                                        02359538
SMR   *         INVALID KEY                                             02359647
                                                                        02359738
SMR   *            DISPLAY '* ERROR: CLIENTE NO ENCONTRADO'             02359847
                                                                        02359938
SMR   *         NOT INVALID KEY                                         02360047
                                                                        02360138
SMR   *             MOVE CLI-CLI-NRO TO WS-NAME-DOC.                    02360247
                                                                        02360338
                                                                        02360539
                                                                        02360639
SMR        MOVE AT-CS-TIP-DOC TO WS-CS-CLI-TDOC                         02360747
SMR        MOVE AT-CS-NRO-DOC TO WS-CS-CLI-NDOC                         02360847
                                                                        02360947
             EXEC SQL                                                   02361047
SMR          SELECT  CS_CLI_NOM                                         02361147
                                                                        02361247
SMR          INTO                                                       02361347
SMR                                                                     02361447
SMR               :WS-CS-CLI-NOM                                        02361547
                                                                        02361647
SMR          FROM ALU0054.CSCLIENT                                      02361747
SMR          WHERE CS_CLI_TDOC  = :WS-CS-CLI-TDOC  AND                  02361847
SMR                CS_CLI_NDOC  = :WS-CS-CLI-NDOC                       02361947
                                                                        02362047
SMR        END-EXEC.                                                    02362147
                                                                        02362247
SMR        MOVE SQLCODE  TO WS-SQLCODE                                  02362347
                                                                        02362447
SMR        EVALUATE TRUE                                                02362547
                                                                        02362647
SMR        WHEN SQLCODE EQUAL ZEROS                                     02362747
                                                                        02362847
                MOVE WS-CS-CLI-NOM  TO WS-NAME-DOC                      02362948
SMR   *         SET WS-FOUND TO TRUE                                    02363047
                                                                        02363147
SMR        WHEN SQLCODE EQUAL +100                                      02363247
                                                                        02363347
SMR   *         SET WS-NOT-FOUND TO TRUE                                02363447
SMR        DISPLAY 'NO SE HALLO EL CLIENTE ' AT-CS-TIP-DOC              02363547
                                             AT-CS-NRO-DOC              02363647
                                                                        02363747
SMR         WHEN OTHER                                                  02363847
                                                                        02363947
SMR              MOVE SQLCODE  TO WS-SQLCODE                            02364047
SMR              DISPLAY 'ERROR SEARCH CLIENTE '   WS-SQLCODE           02364147
SMR              SET WS-EOP TO TRUE                                     02364248
                                                                        02364347
SMR         END-EVALUATE.                                               02364447
                                                                        02364539
       7000F-SEARCH-CUST. EXIT.                                         02364648
                                                                        02364748
      ******************************************************************02364802
      * CIERRE DE LOS ARCHIVOS DEL PROGRAMA                            *02364902
      ******************************************************************02365002
                                                                        02366002
       9999I-END.                                                       02370003
                                                                        02380002
SMR   *     CLOSE VISITA.                                               02500047
                                                                        02510002
SMR   *     IF WS-FS-VISIT IS NOT EQUAL '00'                            02520047
SMR   *        DISPLAY 'ERROR EN CLOSE VISITA = ' WS-FS-VISIT           02530047
SMR   *        MOVE 9999 TO RETURN-CODE                                 02540047
SMR   *        SET WS-EOP TO TRUE                                       02550047
SMR   *     END-IF.                                                     02560047
                                                                        02570002
                                                                        02580002
SMR         EXEC SQL CLOSE CUR-VISIT END-EXEC.                          02581047
                                                                        02582047
SMR           IF SQLCODE NOT EQUAL ZEROS                                02583047
SMR              MOVE SQLCODE TO WS-SQLCODE                             02584047
SMR   *          DISPLAY 'ERROR CLOSE CURSOR 1 = ' WS-SQLCODE           02585047
SMR           END-IF.                                                   02586047
                                                                        02587047
SMR   *     CLOSE CUSTOMER.                                             02590048
                                                                        02600037
SMR   *     IF WS-FS-CUST IS NOT EQUAL '00'                             02610048
SMR   *        DISPLAY 'ERROR EN CLOSE VISITA = ' WS-FS-CUST            02620048
SMR   *        MOVE 9999 TO RETURN-CODE                                 02630048
SMR   *        SET WS-EOP TO TRUE                                       02640048
SMR   *     END-IF.                                                     02650048
                                                                        02660037
                                                                        02670037
            CLOSE LISTADO.                                              02860002
                                                                        02870002
            IF WS-FS-LISTA IS NOT EQUAL '00'                            02880002
               DISPLAY 'ERROR EN CLOSE LISTADO = ' WS-FS-LISTA          02890002
               MOVE 9999 TO RETURN-CODE                                 02900002
               SET WS-EOP TO TRUE                                       02910045
            END-IF.                                                     02920002
                                                                        03020002
       9999F-END. EXIT.                                                 03030003
      *-------------------------------><-------------------------------*03030103

