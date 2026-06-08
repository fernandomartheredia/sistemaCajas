       IDENTIFICATION DIVISION.                                         00020057
SMR    PROGRAM-ID CSABMDB2.                                             00030059
       AUTHOR SMKRALJEVIC.                                              00040000
      ******************************************************************00050000
      *                                                                *00060000
SMR   *  PROGRAMA GESTION CONTRATOS: ALU0054.CSALTER                   *00070060
      *                              ALU0054.CURSOS.CONTRATO.KSDS.VSAM *00080000
      *  SALIDA CON REGISTROS VALIDADOS SATISFACTORIAMENTE             *00090057
      *  SALIDA ES QSAM: ALU0054.CURSOS.CONT.VALIDADO                  *00100057
      *                                                                *00110000
      ******************************************************************00120000
                                                                        00130000
       ENVIRONMENT DIVISION.                                            00140000
       CONFIGURATION SECTION.                                           00150000
       SPECIAL-NAMES.                                                   00160000
           DECIMAL-POINT IS COMMA.                                      00170000
                                                                        00180000
       INPUT-OUTPUT SECTION.                                            00190000
       FILE-CONTROL.                                                    00200000
                                                                        00210057
      * LAYOUT FILE NOVEDAD RELACION CLIENTE/CAJA                       00220057
      *    COPY CFSELNOV.                                               00230068
                                                                        00240057
             SELECT NOVEDAD ASSIGN DDNOV                                00240168
      *            ORGANIZATION IS INDEXED                              00240268
      *           ACCESS MODE IS SEQUENTIAL                             00240368
      *            RECORD KEY IS KEY-NOV                                00240468
      *            ALTERNATE KEY KEY-NOV-ALT WITHOUT DUPLICATES         00240568
                    FILE STATUS IS WS-FS-NOV.                           00240668
                                                                        00240768
SMR   * SE ELIMINA LA SELECT DEL ARCHIVO ALU0054.CAJAS.KSDS.VSAM        00241060
SMR   * DADO QUE SE REEMPLAZA EL MISMO POR LA TABLA ALU0054.CSMAES      00242060
                                                                        00243060
SMR   * LAYOUT FILE CAJAS                                               00250060
SMR   *    COPY CFSELCAJ.                                               00260068
                                                                        00270057
SMR   * SE ELIMINA LA SELECT DEL ARCHIVO ALU0054.CLIENTE.KSDS.VSAM      00271060
SMR   * DADO QUE SE REEMPLAZA EL MISMO POR LA TABLA ALU0054.CSCLIENT    00272060
                                                                        00273060
SMR   * LAYOUT FILE CLIENTE/PERSONA                                     00280060
SMR   *    COPY CFSELCLI.                                               00290068
                                                                        00300057
SMR   * SE ELIMINA LA SELECT DEL ARCHIVO ALU0054.RELACION.KSDS.VSAM     00301060
SMR   * DADO QUE SE REEMPLAZA EL MISMO POR LA TABLA ALU0054.CSALTER     00302060
                                                                        00303060
SMR   * LAYOUT FILE RELACION CLIENTE/CAJA                               00310060
SMR   *    COPY CFSELREL.                                               00320068
                                                                        00330057
SMR   * SE ELIMINA LA SELECT DEL ARCHIVO ALU0054.BAJREL.KSDS.VSAM       00331060
SMR   * DADO QUE SE REEMPLAZA EL MISMO POR LA TABLA ALU0054.CSBAJAS     00332060
                                                                        00333060
SMR   * LAYOUT FILE BAJA RELACION CLIENTE/CAJA                          00340060
                                                                        00350057
SMR   *    SELECT BAJARELA ASSIGN DDBJRELA                              00360060
SMR   *       ORGANIZATION IS INDEXED                                   00370060
SMR   *       ACCESS MODE IS RANDOM                                     00380060
SMR   *       RECORD KEY IS KEY-BJ-RELA                                 00390060
SMR   *       FILE STATUS IS WS-FS-BJRELA.                              00400060
                                                                        00410057
      * LAYOUT FILE LISTADO NOVEDADES ERRONEAS                          00420057
                                                                        00430057
           SELECT LISTADO ASSIGN DDLISTA                                00440057
               FILE STATUS IS WS-FS-LISTA.                              00450057
                                                                        00460057
       DATA DIVISION.                                                   00470000
       FILE SECTION.                                                    00480000
                                                                        00490057
       FD NOVEDAD                                                       00500000
           BLOCK CONTAINS 0 RECORDS                                     00510057
           RECORDING MODE IS F.                                         00520057
                                                                        00530057
       01 REG-NOV-REL PIC X(82).                                        00540057
                                                                        00550057
SMR   * SE ELIMINA LA FD DEL ARCHIVO ALU0054.CAJAS.KSDS.VSAM            00551060
SMR   * DADO QUE SE REEMPLAZA EL MISMO POR LA TABLA ALU0054.CSMAES      00552060
SMR   *FD CAJA.                                                         00560060
SMR   *COPY CFDFCAJ.                                                    00570060
                                                                        00580057
SMR   * SE ELIMINA LA FD DEL ARCHIVO ALU0054.CLIENTE.KSDS.VSAM          00581060
SMR   * DADO QUE SE REEMPLAZA EL MISMO POR LA TABLA ALU0054.CSCLIENT    00582060
SMR   *FD CLIENTE.                                                      00590060
SMR   *COPY CFDFCLI.                                                    00600060
                                                                        00610057
SMR   * SE ELIMINA LA FD DEL ARCHIVO ALU0054.RELACION.KSDS.VSAM         00611060
SMR   * DADO QUE SE REEMPLAZA EL MISMO POR LA TABLA ALU0054.CSALTER     00612060
SMR   *FD RELACION.                                                     00620060
SMR   *COPY CFDFREL.                                                    00630060
                                                                        00640057
SMR   * SE ELIMINA LA SELECT DEL ARCHIVO ALU0054.BAJREL.KSDS.VSAM       00641060
SMR   * DADO QUE SE REEMPLAZA EL MISMO POR LA TABLA ALU0054.CSBAJAS     00642060
SMR   *FD BAJARELA.                                                     00650060
SMR   *01 REG-BJ-RELA.                                                  00660060
SMR   *   03 KEY-BJ-RELA.                                               00670060
SMR   *      05 KEY-BJ-TIPDOC    PIC X(02).                             00680060
SMR   *      05 KEY-BJ-NRODOC    PIC 9(11).                             00690060
SMR   *      05 KEY-BJ-NROBOX    PIC 9(03).                             00700060
SMR   *      05 KEY-BJ-FECHA     PIC 9(08).                             00710060
SMR   *   03 FILLER              PIC X(56).                             00720060
                                                                        00730057
       FD LISTADO                                                       00740057
           BLOCK CONTAINS 0 RECORDS                                     00750057
           RECORDING MODE IS F.                                         00760057
                                                                        00770057
       01 REG-LISTA              PIC X(132).                            00780057
                                                                        00790057
                                                                        00800057
      ******************************************************************00810000
       WORKING-STORAGE SECTION.                                         00820000
      ******************************************************************00830000
       77 FILLER          PIC X(26) VALUE '* BEGIN WORKING-STORAGE *'.  00840000
       77 FILLER          PIC X(26) VALUE '* CODIGOS RETORNO FILES  *'. 00850000
                                                                        00860057
       77 WS-COUNT-LINE   PIC 99             VALUE 68.                  00870057
       77 WS-COUNT-PAGE   PIC 99             VALUE 01.                  00880057
                                                                        00890057
       77 WS-ERROR-NOV    PIC X(20) VALUE "TIPO NOVEDAD ERRONEA".       00900057
                                                                        00910057
                                                                        00920057
      ********************* FILE STATUS ********************************00930057
       77 WS-FS-NOV       PIC XX VALUE SPACES.                          00940057
       77 WS-FS-LISTA     PIC XX VALUE SPACES.                          00940160
                                                                        00940260
      * VARIABLE PARA CONTROLAR SQLCODE                                 00940360
SMR    77  WS-SQLCODE    PIC +++999 USAGE DISPLAY VALUE ZEROS.          00940460
                                                                        00941060
SMR   * NO SE CONTROLA FILE STATUS DE ARCHIVOS REEMPLAZADOS PRO TABLAS  00942060
SMR   * DB2                                                             00943060
                                                                        00944060
SMR   *77 WS-FS-BOX       PIC XX VALUE SPACES.                          00950060
SMR   *77 WS-FS-CLI       PIC XX VALUE SPACES.                          00960060
SMR   *77 WS-FS-RELA      PIC XX VALUE SPACES.                          00970060
SMR   *77 WS-FS-BJRELA    PIC XX VALUE SPACES.                          00980060
                                                                        01000057
      ********************** END READ **********************************01010057
       01  WS-END-READ           PIC X.                                 01020057
           88 WS-EOF                   VALUE 'Y'.                       01030057
           88 WS-NOT-EOF               VALUE 'N'.                       01040057
                                                                        01050057
       01  WS-STATUS-ERROR  PIC X.                                      01060000
           88  WS-SI-ERROR            VALUE 'Y'.                        01070000
           88  WS-NO-ERROR            VALUE 'N'.                        01080000
                                                                        01090057
                                                                        01100057
      **********************               *****************************01110057
                                                                        01120057
       77 WS-VALID-RECORD               PIC X.                          01130057
          88 WS-VALID                                VALUE 'Y'.         01140057
          88 WS-NOT-VALID                             VALUE 'N'.        01150057
                                                                        01160057
       77 WS-SEARCH-DATA                PIC X.                          01170057
          88 WS-SEARCH-OK                            VALUE 'Y'.         01180057
          88 WS-SEARCH-NOK                           VALUE 'N'.         01190057
                                                                        01200057
       77 WS-SEARCH-RECORD               PIC X.                         01210057
          88 WS-FOUND                                VALUE 'Y'.         01220057
          88 WS-NOT-FOUND                            VALUE 'N'.         01230057
                                                                        01240057
       77 WS-CHANGE                     PIC X.                          01250057
          88 WS-CHANGED                             VALUE 'Y'.          01260057
          88 WS-NO-CHANGED                          VALUE 'N'.          01270057
                                                                        01280057
       77 WS-READING                      PIC X.                        01290057
          88 WS-READ                                VALUE 'Y'.          01300057
          88 WS-NOT-READ                            VALUE 'N'.          01310057
                                                                        01320057
      ********************** ACCEPTED DATE *****************************01330057
                                                                        01340057
       01 WS-DATE-ACCEPT.                                               01350057
          03 WS-ACC-YEAR               PIC 9(2).                        01360057
          03 WS-ACC-MONTH              PIC 9(2).                        01370057
          03 WS-ACC-DAY                PIC 9(2).                        01380057
                                                                        01390057
       01 WS-CENTURY.                                                   01400057
          03 WS-CENT               PIC 9(2)       VALUE 20.             01410057
          03 WS-CENT-YEAR          PIC 9(2).                            01420057
                                                                        01430057
SMR    01 WS-CURRENT-DATE-TIME.                                         01431069
SMR       05 WS-CURRENT-DATE.                                           01432069
SMR          10 WS-CURRENT-DATE-YEAR         PIC 9(4).                  01433069
SMR          10 WS-CURRENT-DATE-MONTH        PIC 9(2).                  01434069
SMR          10 WS-CURRENT-DATE-DAY          PIC 9(2).                  01435069
SMR       05 WS-CURRENT-TIME.                                           01436069
SMR          10 WS-CURRENT-TIME-HOUR         PIC 9(2).                  01437069
SMR          10 WS-CURRENT-TIME-MINUTE       PIC 9(2).                  01438069
SMR          10 WS-CURRENT-TIME-SECOND       PIC 9(2).                  01439069
SMR          10 WS-CURRENT-TIME-MILLIS       PIC 9(2).                  01439169
SMR   *   05 WS-DIFF-FROM-GMT                PIC S9(4).                 01439269
                                                                        01439369
SMR    01 WS-TIMESTAMP.                                                 01439469
SMR       05 WS-TS-YYYY PIC X(4).                                       01439569
SMR       05 FILLER     PIC X VALUE "-".                                01439669
SMR       05 WS-TS-MM   PIC X(2).                                       01439769
SMR       05 FILLER     PIC X VALUE "-".                                01439869
SMR       05 WS-TS-DD   PIC X(2).                                       01439969
SMR       05 FILLER     PIC X VALUE "-".                                01440069
SMR       05 WS-TS-HH   PIC X(2).                                       01440169
SMR       05 FILLER     PIC X VALUE ".".                                01440269
SMR       05 WS-TS-MI   PIC X(2).                                       01440369
SMR       05 FILLER     PIC X VALUE ".".                                01440469
SMR       05 WS-TS-SS   PIC X(2).                                       01440569
SMR       05 FILLER     PIC X VALUE ".".                                01440669
SMR       05 WS-TS-ML   PIC X(2).                                       01440769
SMR   *   05 WS-TS-DIFF PIC X(5).                                       01440869
                                                                        01440969
       01 WS-FILLED-BLANK        PIC X(133)         VALUE ALL ' '.      01441069
                                                                        01450069
SMR    01 IN-FECHA-NOV.                                                 01451068
SMR       03 IN-ANIO              PIC 9999           VALUE ZEROS.       01452068
SMR       03 IN-MES               PIC 99             VALUE ZEROS.       01453068
SMR       03 IN-DIA               PIC 99             VALUE ZEROS.       01454068
                                                                        01455068
SMR    01 IN-FECHA-NOV2.                                                01456068
SMR       03 IN-ANIO2             PIC 9999           VALUE ZEROS.       01457068
SMR       03 FILLER               PIC X              VALUE '-'.         01458068
SMR       03 IN-MES2              PIC 99             VALUE ZEROS.       01459068
SMR       03 FILLER               PIC X              VALUE '-'.         01459168
SMR      03 IN-DIA2              PIC 99             VALUE ZEROS.        01459268
                                                                        01459368
SMR    01 IN-FECHA                PIC X(10)          VALUE ZEROS.       01459468
                                                                        01460057
      ********************** LAYOUTS FILES  ****************************01470057
                                                                        01480057
SMR   * COPY CSNOVREL.                                                  01481068
SMR    01  NOV-RELA.                                                    01482068
SMR        03  NOV-TIPO-NOVEDAD      PIC X.                             01483068
SMR   * NOV-TIPO-NOVEDAD = A ALTA; B BAJA; M MODIFICACION               01484068
SMR        03  NOV-CLAVE-REL.                                           01485068
SMR           05  NOV-TIP-DOC        PIC X(02).                         01486068
SMR   * NOV-TIP-DOC = 'DU' 'PA' 'PE'                                    01487068
SMR           05  NOV-NRO-DOC        PIC 9(11).                         01488068
SMR           05  NOV-NRO-CAJA       PIC 9(03).                         01489068
SMR                                                                     01489168
SMR        03  NOV-NRO-CTA           PIC 9(05).                         01489268
SMR        03  NOV-AUTORIZADO.                                          01489368
SMR           05  NOV-AUT-TDOC       PIC X(02).                         01489468
SMR           05  NOV-AUT-NDOC       PIC 9(11).                         01489568
SMR   * SI ES IGUAL A ESPACIOS IMPLICA QUE NO HAY AUT PARA DAR DE ALTA  01489668
SMR                                                                     01489768
SMR        03  NOV-PORC-BONIF-COMI   PIC 9(03).                         01489868
SMR        03  NOV-FECHA             PIC 9(08).                         01489968
SMR   * NOV-FECHA SI TIPO DE NOVEDAD ES A, FECHA DE ALTA                01490068
SMR   *           SI TIPO DE NOVEDAD ES B, FECHA DE BAJA.               01490168
SMR        03  FILLER                PIC X(33).                         01490268
SMR                                                                     01490368
SMR   * DESPUES DEFINIR SI HAY QUE LISTAR O DISPLAYAR                   01490468
SMR   * TANTO ERRORES COMO REG CORRECTOS                                01490568
SMR   * COPY TITULO.                                                    01491068
                                                                        01500060
SMR    01 WS-FILLED             PIC X(132) VALUE ALL '*'.               01500168
                                                                        01500268
SMR    01 WS-TITLE-CENTRAL.                                             01500368
SMR       03 FILLER             PIC X(02)  VALUE '* '.                  01500468
SMR       03 WS-NAME-PGM        PIC X(12)  VALUE 'PGMXXXXX'.            01500568
SMR       03 FILLER             PIC X(32)  VALUE SPACES.                01500668
SMR       03 WS-NAME-LIS        PIC X(50)  VALUE SPACES.                01500768
SMR       03 FILLER             PIC X(24)  VALUE SPACES.                01500868
SMR       03 WS-TIT-DATE.                                               01500968
SMR          05 WS-DAY          PIC 9(02)  VALUE ZEROS.                 01501068
SMR          05 FILLER          PIC X      VALUE '-'.                   01501168
SMR          05 WS-MONTH        PIC 9(02)  VALUE ZEROS.                 01501268
SMR          05 FILLER          PIC X      VALUE '-'.                   01501368
SMR          05 WS-YEAR         PIC 9(04)  VALUE ZEROS.                 01501468
SMR       03 FILLER             PIC X(02)  VALUE ' *'.                  01501568
                                                                        01501668
SMR    01 WS-TITLE-SECOND.                                              01501768
SMR       03 FILLER             PIC X(118) VALUE '*'.                   01501868
SMR       03 FILLER             PIC X(10)  VALUE 'PAGINA N° '.          01501968
SMR       03 WS-NRO-PAGE        PIC 9(02)  VALUE ZEROS.                 01502068
SMR       03 FILLER             PIC X(02)  VALUE ' *'.                  01502168
                                                                        01502268
SMR   * NO SE INCLUYEN LAS COPYS DE LOS ARCHIVOS REEMPLAZADOS           01502360
SMR   * POR TABLAS DB2                                                  01502460
                                                                        01503060
SMR   * COPY CSRELAC.                                                   01510060
SMR   * COPY CSCAJA.                                                    01530060
SMR   * COPY CSBAJREL.                                                  01540060
SMR   * COPY CSCLIEN.                                                   01550060
                                                                        01560057
      ************** VARIABLES PARA ACCESO DB2 *************************01561062
                                                                        01562062
       01  WS-RELA.                                                     01562162
           03  NOV-TIP-NOV            PIC X.                            01562262
      * NOV-TIPO-NOVEDAD = A ALTA; B BAJA; M MODIFICACION               01562362
           03  NOV-KEY-REL.                                             01562462
              05  NOV-TDOC            PIC X(02).                        01562562
      * NOV-TIP-DOC = 'DU' 'PA' 'PE'                                    01562662
              05  NOV-NDOC            PIC S9(11)V USAGE COMP-3.         01562762
              05  NOV-NCAJA           PIC S9(3)V  USAGE COMP-3.         01562862
                                                                        01562962
           03  NOV-NCTA               PIC S9(5)V  USAGE COMP-3.         01563062
           03  NOV-AUTORIZADO.                                          01563162
              05  NOV-ATDOC           PIC X(02).                        01563262
              05  NOV-ANDOC           PIC S9(11)V USAGE COMP-3.         01563362
      * SI ES IGUAL A ESPACIOS IMPLICA QUE NO HAY AUT PARA DAR DE ALTA  01563462
                                                                        01563562
           03  NOV-BONIF              PIC 9(03).                        01563662
           03  NOV-DATE               PIC 9(08).                        01563762
                                                                        01563862
SMR    01 WS-NROCAJA             PIC S9(3)V  USAGE COMP-3.              01563974
SMR    01 WS-TIPDOC              PIC X(2).                              01564074
SMR    01 WS-NRODOC              PIC S9(11)V USAGE COMP-3.              01565074
SMR    01 WS-AUT-TDOC            PIC X(2).                              01566074
SMR    01 WS-AUT-NDOC            PIC S9(11)V USAGE COMP-3.              01567074
SMR    01 WS-BONIF               PIC S9(3)V  USAGE COMP-3.              01568074
SMR    01 WS-NROCUENTA           PIC S9(5)V  USAGE COMP-3.              01569074
      ********************* LAYOUT LOG NOVEDADES ***********************01570057
                                                                        01580057
       01 IMP-SUBTITLE.                                                 01590057
          03 FILLER          PIC X(14) VALUE '    TIPO NOV |'.          01600057
          03 FILLER          PIC X(12) VALUE 'TIPDOC TIT |'.            01610057
          03 FILLER          PIC X(12) VALUE 'NRODOC TIT |'.            01620057
          03 FILLER          PIC X(21) VALUE '  NUMERO DE CAJA    |'.   01630057
          03 FILLER          PIC X(12) VALUE 'NRO CUENTA |'.            01640057
          03 FILLER          PIC X(12) VALUE 'TIPDOC AUT |'.            01650057
          03 FILLER          PIC X(12) VALUE 'NRODOC AUT |'.            01660057
          03 FILLER          PIC X(16) VALUE '% BONIFICACION |'.        01670057
          03 FILLER          PIC X(09) VALUE 'FECHA    '.               01680057
SMR   *   03 FILLER          PIC X(07) VALUE 'ESTADO|'.                 01690060
SMR   *   03 FILLER          PIC X(33)                                  01700060
SMR   *                   VALUE 'DETALLE                        |'.     01710060
                                                                        01720057
       01 IMP-DETAIL-NOV.                                               01730057
          03 FILLER          PIC X(08) VALUE SPACES.                    01740057
          03 IMP-TIPNOV      PIC X     VALUE SPACES.                    01750057
          03 FILLER          PIC X(09) VALUE '    |    '.               01760057
          03 IMP-TDOC-TIT    PIC X(02) VALUE SPACES.                    01770057
          03 FILLER          PIC X(06) VALUE '     |'.                  01780057
          03 IMP-NDOC-TIT    PIC 9(11) VALUE ZEROS.                     01790057
          03 FILLER          PIC X(09) VALUE '|        '.               01800057
          03 IMP-NRO-CAJA    PIC 9(03) VALUE ZEROS.                     01810057
          03 FILLER          PIC X(13) VALUE '         |   '.           01820057
          03 IMP-NRO-CUENTA  PIC 9(05) VALUE ZEROS.                     01830057
          03 FILLER          PIC X(08) VALUE '   |    '.                01840057
          03 IMP-TDOC-AUT    PIC X(02) VALUE SPACES.                    01850057
          03 FILLER          PIC X(06) VALUE '     |'.                  01860057
          03 IMP-NDOC-AUT    PIC 9(11) VALUE ZEROS.                     01870057
          03 FILLER          PIC X(06) VALUE '|     '.                  01880057
          03 IMP-BONIF       PIC 9(03) VALUE ZEROS.                     01890057
          03 FILLER          PIC X(08) VALUE '       |'.                01900057
          03 IMP-FEC-NOV     PIC 9(08) VALUE ZEROS.                     01910057
SMR   *   03 FILLER          PIC X(04) VALUE ' |  '.                    01920060
SMR   *   03 IMP-EST-NOV     PIC X(03) VALUE SPACES.                    01930060
SMR   *   03 FILLER          PIC X(03) VALUE ' | '.                     01940060
SMR   *   03 IMP-DET-NOV     PIC X(30) VALUE SPACES.                    01950060
                                                                        01960057
       01 IMP-ERROR-LINE.                                               01970057
          03 FILLER         PIC X(06) VALUE 'ERROR:'.                   01980057
          03 FILLER         PIC X(02) VALUE SPACES.                     01990057
          03 ERR1           PIC XX    VALUE SPACES.                     02000057
          03 FILLER         PIC X(03) VALUE SPACES.                     02010057
          03 ERR2           PIC X(25) VALUE SPACES.                     02020057
          03 ERR3           PIC X(21) VALUE SPACES.                     02030057
          03 FILLER         PIC X(05) VALUE SPACES.                     02040057
          03 ERR4           PIC XX    VALUE SPACES.                     02050057
          03 FILLER         PIC X(04) VALUE SPACES.                     02060057
          03 ERR5           PIC X(25) VALUE SPACES.                     02070057
          03 FILLER         PIC X(07) VALUE SPACES.                     02080057
          03 ERR6           PIC XX    VALUE SPACES.                     02090057
          03 FILLER         PIC X(10) VALUE SPACES.                     02100057
          03 ERR7           PIC XX    VALUE SPACES.                     02110057
                                                                        02120057
       01 IMP-RIGHT-LINE.                                               02130057
          03 FILLER         PIC X(132)                                  02140057
                      VALUE 'REGISTRO DE NOVEDAD VALIDADO'.             02150057
                                                                        02160057
       01 IMP-NOCHANGE-LINE.                                            02170057
          03 FILLER         PIC X(132)                                  02180057
                     VALUE 'ERROR: NO HAY CAMBIOS A REALIZAR'.          02190057
                                                                        02200057
       01 IMP-ERROR-DETAIL.                                             02210057
          03 FILLER         PIC X(06) VALUE SPACES.                     02220057
          03 ERR8           PIC XX    VALUE SPACES.                     02230057
          03 FILLER         PIC X(10) VALUE SPACES.                     02240057
          03 ERR9           PIC XX    VALUE SPACES.                     02250057
          03 FILLER         PIC X(05) VALUE SPACES.                     02260057
                                                                        02270057
       01 IMP-ERROR-DETAIL2.                                            02280057
          03 FILLER         PIC X(09) VALUE SPACES.                     02290057
          03 ERR10          PIC XX    VALUE SPACES.                     02300057
          03 FILLER         PIC X(10) VALUE SPACES.                     02310057
                                                                        02320057
       01 IMP-ERROR-DETAIL3.                                            02330057
          03 FILLER         PIC X(06) VALUE SPACES.                     02340057
          03 ERR11          PIC XX    VALUE SPACES.                     02350057
          03 FILLER         PIC X(10) VALUE SPACES.                     02360057
          03 ERR12          PIC XX    VALUE SPACES.                     02370057
          03 FILLER         PIC X(05) VALUE SPACES.                     02380057
                                                                        02390057
       77 ERR13                   PIC X(25)                             02400057
               VALUE ' CLIENTE NO ENCONTRADO   '.                       02410057
       77 ERR14                   PIC X(24)                             02420057
               VALUE '  CAJA NO DISPONIBLE    '.                        02430057
       77 ERR15                   PIC X(132)                            02440057
               VALUE 'ERROR: RELACION NO ENCONTRADA'.                   02450057
       77 ERR16                   PIC X(132)                            02460057
               VALUE 'ERROR:  DI - DATOS INVALIDOS'.                    02470057
       77 ERR17                   PIC X(132)                            02480057
                VALUE 'ERROR:  REGISTRO DE NOVEDAD VACIO'.              02490057
                                                                        02500000
SMR    77 ERR18                   PIC X(132)                            02501068
SMR             VALUE 'ERROR:  REGISTRO DUPLICADO EN RELACION'.         02502068
                                                                        02503068
       01  IMP-DATE.                                                    02510057
           03 IMP-DATE-YEAR       PIC 9999           VALUE ZEROS.       02520057
           03 IMP-DATE-MONTH      PIC 99             VALUE ZEROS.       02530057
           03 IMP-DATE-DAY        PIC 99             VALUE ZEROS.       02540057
                                                                        02550057
       01  WS-PGMRUFEC            PIC X(8)           VALUE 'PGMRUFEC'.  02560060
                                                                        02570057
      ********************** PGMRUFEC **********************************02580057
       01  WS-CURR-DATE.                                                02590057
           02 WS-CURR-YEAR          PIC 9(4).                           02600057
           02 WS-CURR-MONTH         PIC 9(2).                           02610057
           02 WS-CURR-DAY           PIC 9(2).                           02620057
      ******************************************************************02630057
       01 LK-AREA.                                                      02650057
          03 LK-DATE.                                                   02660057
             05 LK-YEAR   PIC 9999.                                     02670057
             05 LK-MONTH  PIC 99.                                       02680057
             05 LK-DAY    PIC 99.                                       02690057
          03 FILLER       PIC X(22).                                    02700057
                                                                        02710057
SMR   ***************************************************************** 02711060
SMR   * INCLUDE AREA COMUNICACIONES SQL                                 02712060
SMR   ***************************************************************** 02713060
SMR             EXEC SQL                                                02714060
                                                                        02715060
SMR               INCLUDE SQLCA                                         02716060
                                                                        02717060
SMR             END-EXEC.                                               02718060
                                                                        02719060
SMR   ***************************************************************** 02719160
SMR   * INCLUDE TABLA DB2 ALU0054.CSMAES                                02719260
SMR   ***************************************************************** 02719360
SMR             EXEC SQL                                                02719460
                                                                        02719560
SMR               INCLUDE CSMAES                                        02719660
                                                                        02719760
SMR             END-EXEC.                                               02719860
                                                                        02719960
SMR   ***************************************************************** 02720060
SMR   * INCLUDE TABLA DB2 ALU0054.CSALTER                               02720160
SMR   ***************************************************************** 02720260
SMR             EXEC SQL                                                02720360
                                                                        02720460
SMR               INCLUDE CSALTER                                       02720560
                                                                        02720660
SMR             END-EXEC.                                               02720760
                                                                        02720860
SMR   ***************************************************************** 02720960
SMR   * INCLUDE TABLA DB2 ALU0054.CSBAJAS                               02721060
SMR   ***************************************************************** 02721160
SMR             EXEC SQL                                                02721260
                                                                        02721360
SMR               INCLUDE CSBAJAS                                       02721460
                                                                        02721560
SMR             END-EXEC.                                               02721660
SMR   ***************************************************************** 02721760
SMR   * INCLUDE TABLA DB2 ALU0054.CSCLIENT                              02721860
SMR   ***************************************************************** 02721960
SMR             EXEC SQL                                                02722060
                                                                        02722160
SMR               INCLUDE CSCLI                                         02722260
                                                                        02722360
SMR             END-EXEC.                                               02722460
                                                                        02723057
      ******************************************************************02730057
       PROCEDURE DIVISION.                                              02740000
      ******************************************************************02750057
                                                                        02760057
      ******************************************************************02770000
      *  CUERPO PRINCIPAL DEL PROGRAMA                                 *02780000
      ******************************************************************02790000
       MAIN-PROGRAM-BEGIN.                                              02800000
                                                                        02810000
           PERFORM 1000I-BEGIN                                          02820060
              THRU 1000F-BEGIN.                                         02830068
                                                                        02840000
           PERFORM 2000I-PROCESS                                        02850060
              THRU 2000F-PROCESS                                        02860060
               UNTIL WS-EOF.                                            02861060
                                                                        02870000
           PERFORM 9999I-END                                            02880060
              THRU 9999F-END.                                           02890060
                                                                        02900000
       MAIN-PROGRAM-FINAL.                                              02910000
                                                                        02920000
                                                                        02930000
           GOBACK.                                                      02940000
                                                                        02950057
                                                                        02960057
      ******************************************************************02970057
      * BEGIN OPEN FILES AND FIRST READ                                *02980057
      ******************************************************************02990057
                                                                        03000057
       1000I-BEGIN.                                                     03010000
                                                                        03020057
           SET WS-NOT-READ TO TRUE.                                     03030057
                                                                        03040057
           ACCEPT WS-DATE-ACCEPT FROM DATE.                             03050057
                                                                        03060057
           MOVE WS-ACC-YEAR    TO WS-CENT-YEAR.                         03070057
           MOVE WS-ACC-DAY     TO WS-DAY.                               03080068
           MOVE WS-ACC-MONTH   TO WS-MONTH.                             03090057
           MOVE WS-CENTURY     TO WS-YEAR.                              03100057
                                                                        03110057
           SET WS-NOT-EOF TO TRUE.                                      03120057
                                                                        03130057
                                                                        03140057
           OPEN INPUT NOVEDAD.                                          03150057
                                                                        03160057
           IF WS-FS-NOV IS NOT EQUAL '00'                               03170057
                                                                        03180057
              DISPLAY 'ERROR EN OPEN NOVEDAD = ' WS-FS-NOV              03190057
              MOVE 9999 TO RETURN-CODE                                  03200057
              SET WS-EOF TO TRUE                                        03210057
                                                                        03220057
           END-IF.                                                      03230057
                                                                        03240057
SMR   * NO SE ABRE EL ARCHIVO ALU0054.CAJAS.KSDS.VSAM DADO QUE ES       03250060
SMR   * REEMPLAZADO POR LA TABLA DB2 CSMAES                             03251060
                                                                        03252060
SMR   *    OPEN I-O CAJA.                                               03260060
                                                                        03270057
SMR   *    IF WS-FS-BOX IS NOT EQUAL '00'                               03280060
SMR   *       DISPLAY 'ERROR EN OPEN CAJA = ' WS-FS-BOX                 03290060
SMR   *       MOVE 9999 TO RETURN-CODE                                  03300060
SMR   *       SET WS-EOF TO TRUE                                        03310060
                                                                        03320057
SMR   *    END-IF.                                                      03330060
                                                                        03340057
                                                                        03350057
SMR   * NO SE ABRE EL ARCHIVO ALU0054.CLIENTE.KSDS.VSAM DADO QUE ES     03351060
SMR   * REEMPLAZADO POR LA TABLA DB2 CSCLIENT                           03352060
SMR   *    OPEN I-O CLIENTE.                                            03360060
                                                                        03370057
SMR   *    IF WS-FS-CLI IS NOT EQUAL '00'                               03380060
SMR   *       DISPLAY 'ERROR EN OPEN CLIENTE = ' WS-FS-CLI              03390060
SMR   *       MOVE 9999 TO RETURN-CODE                                  03400060
SMR   *       SET WS-EOF TO TRUE                                        03410060
                                                                        03420057
SMR   *    END-IF.                                                      03430060
                                                                        03440057
                                                                        03450057
SMR   * NO SE ABRE EL ARCHIVO ALU0054.RELACION.KSDS.VSAM DADO QUE ES    03451060
SMR   * REEMPLAZADO POR LA TABLA DB2 CSALTER                            03452060
SMR   *    OPEN I-O RELACION                                            03460060
                                                                        03470057
SMR   *    IF WS-FS-RELA IS NOT EQUAL '00'                              03480060
SMR   *       DISPLAY 'ERROR EN OPEN RELACION = ' WS-FS-RELA            03490060
SMR   *       MOVE 9999 TO RETURN-CODE                                  03500060
SMR   *       SET WS-EOF TO TRUE                                        03510060
                                                                        03520057
SMR   *    END-IF.                                                      03530060
                                                                        03540057
                                                                        03550057
SMR   * NO SE ABRE EL ARCHIVO ALU0054.BAJREL.KSDS.VSAM DADO QUE ES      03551060
SMR   * REEMPLAZADO POR LA TABLA DB2 CSALTER                            03552060
SMR   *    OPEN I-O BAJARELA.                                           03560060
                                                                        03570057
SMR   *    IF WS-FS-BJRELA IS NOT EQUAL '00'                            03580060
SMR   *       DISPLAY 'ERROR EN OPEN BAJA = '  WS-FS-BJRELA             03590060
SMR   *       MOVE 9999 TO RETURN-CODE                                  03600060
SMR   *       SET WS-EOF TO TRUE                                        03610060
                                                                        03620057
SMR   *    END-IF.                                                      03630060
                                                                        03640057
                                                                        03650057
           OPEN OUTPUT LISTADO.                                         03660057
                                                                        03670057
           IF WS-FS-LISTA IS NOT EQUAL '00'                             03680057
              DISPLAY 'ERROR EN OPEN LISTADO = ' WS-FS-LISTA            03690057
              MOVE 9999 TO RETURN-CODE                                  03700057
              SET WS-EOF TO TRUE                                        03710057
                                                                        03720057
           END-IF.                                                      03730057
                                                                        03740057
           MOVE 'LISTADO DE NOVEDAD RELACION CLIENTE-CAJA'              03750057
                           TO WS-NAME-LIS.                              03760057
SMR        MOVE 'CSABMDB2' TO WS-NAME-PGM.                              03770060
                                                                        03780057
              PERFORM 6500I-PRINT-TITLE                                 03781074
                 THRU 6500F-PRINT-TITLE.                                03782075
                                                                        03790057
       1000F-BEGIN. EXIT.                                               03800057
                                                                        03810057
                                                                        03820057
       2000I-PROCESS.                                                   03830057
                                                                        03840057
           SET WS-VALID TO TRUE                                         03850057
           SET WS-SEARCH-OK TO TRUE                                     03860057
           SET WS-NO-CHANGED TO TRUE                                    03870057
                                                                        03880057
           READ NOVEDAD INTO NOV-RELA.                                  03890057
SMR   * MUEVO CAMPOS DEL REGISTRO DE NOVEDAD A VAR DE WORKING           03891064
SMR   * PARA UTILIZAR EN SENTENCIAS SQL                                 03891164
                                                                        03891264
SMR        MOVE NOV-NRO-CAJA        TO WS-NROCAJA                       03892064
SMR        MOVE NOV-TIP-DOC         TO WS-TIPDOC                        03893068
SMR        MOVE NOV-NRO-DOC         TO WS-NRODOC                        03894068
SMR        MOVE NOV-AUT-TDOC        TO WS-AUT-TDOC                      03895068
SMR        MOVE NOV-AUT-NDOC        TO WS-AUT-NDOC                      03896068
SMR        MOVE NOV-PORC-BONIF-COMI TO WS-BONIF                         03897068
SMR        MOVE NOV-NRO-CTA         TO WS-NROCUENTA                     03898068
                                                                        03900057
           EVALUATE WS-FS-NOV                                           03910057
           WHEN '00'                                                    03920000
                                                                        03930057
                SET WS-READ TO TRUE                                     03940057
                                                                        03950057
                PERFORM 2100I-VALIDATE-NOV                              03951062
                   THRU 2100F-VALIDATE-NOV                              03952062
                                                                        03953062
                PERFORM 6200I-MOVE-DETAIL THRU                          03960057
                        6200F-MOVE-DETAIL                               03970057
                                                                        03980057
                PERFORM 6250I-PRINT-DETAIL THRU                         03990057
                        6250F-PRINT-DETAIL                              04000057
                                                                        04010057
                                                                        04040000
           WHEN '10'                                                    04050000
                IF WS-NOT-READ                                          04060057
                   PERFORM 6450I-ERROR-EMPTY  THRU                      04070057
                           6450F-ERROR-EMPTY                            04080057
                END-IF                                                  04090057
                SET WS-EOF TO TRUE                                      04100000
           WHEN OTHER                                                   04110057
                DISPLAY '* ERROR EN LECTURA NOVEDAD = ' WS-FS-NOV       04120000
                                                                        04130057
           END-EVALUATE.                                                04140000
                                                                        04150057
       2000F-PROCESS. EXIT.                                             04160057
                                                                        04170057
                                                                        04180057
      ******************************************************************04190057
      *   VALIDACION DE CAMPOS DE REGISTROS DE NOVEDAD                 *04200057
      ******************************************************************04210057
                                                                        04220057
       2100I-VALIDATE-NOV.                                              04230057
                                                                        04240057
           SET WS-NO-ERROR TO TRUE.                                     04250057
                                                                        04260057
      ******************************************************************04270057
      * VALIDACION DE CONSISTENCIA E INTEGRIDAD DE DATOS               *04280057
      ******************************************************************04290057
                                                                        04300057
           EVALUATE NOV-TIPO-NOVEDAD                                    04310057
             WHEN 'A'                                                   04320057
                PERFORM 2200I-CREATE THRU                               04330057
                        2200F-CREATE                                    04340057
             WHEN 'M'                                                   04350057
                PERFORM 2300I-UPDATE THRU                               04360057
                        2300F-UPDATE                                    04370057
             WHEN 'B'                                                   04380057
                PERFORM 2400I-DELETE THRU                               04390057
                        2400F-DELETE                                    04400057
             WHEN OTHER                                                 04410057
                SET WS-NOT-VALID TO TRUE                                04420057
                SET WS-SI-ERROR TO TRUE                                 04430057
SMR   *         MOVE "NOK"      TO IMP-EST-NOV                          04440060
SMR   *         MOVE WS-ERROR-NOV TO IMP-DET-NOV                        04450060
SMR   *         PERFORM 6300I-PRINT-DETAIL                              04460060
SMR   *                 6300F-PRINT-DETAIL                              04470060
                PERFORM 6400I-ERROR-NOV THRU                            04480057
                        6400F-ERROR-NOV.                                04490057
                                                                        04500057
       2100F-VALIDATE-NOV. EXIT.                                        04510057
                                                                        04520057
                                                                        04530057
       2200I-CREATE.                                                    04540057
                                                                        04550057
           IF NOV-TIP-DOC IS NOT EQUAL TO ('DU' AND 'PA' AND 'PE')      04560057
             MOVE 'DI' TO ERR8                                          04570057
             SET WS-NOT-VALID TO TRUE                                   04580057
           END-IF.                                                      04590057
                                                                        04600057
           IF (NOV-NRO-DOC IS NOT NUMERIC) OR                           04610057
              (NOV-NRO-DOC < 0)                                         04620057
              MOVE 'DI' TO ERR9                                         04630057
              SET WS-NOT-VALID TO TRUE                                  04640057
             END-IF.                                                    04650057
                                                                        04660057
           IF ERR8 IS EQUAL TO 'DI' OR ERR9 IS EQUAL TO 'DI'            04670057
             SET WS-SEARCH-NOK TO TRUE                                  04680057
           END-IF.                                                      04690057
                                                                        04700057
           IF WS-SEARCH-OK                                              04710057
SMR   *       MOVE NOV-TIP-DOC TO KEY-TIPDOC                            04720062
SMR   *       MOVE NOV-NRO-DOC TO KEY-NRODOC                            04730062
SMR   *       DISPLAY NOV-TIP-DOC                                       04740060
SMR   *       DISPLAY '*' KEY-TIPDOC ' ' KEY-NRODOC                     04750060
           PERFORM 4500I-SEARCH-CUST THRU                               04760062
                   4500F-SEARCH-CUST                                    04770062
                                                                        04780057
           IF WS-NOT-FOUND                                              04790057
              MOVE ERR13 TO ERR2                                        04800057
              SET WS-NOT-VALID TO TRUE                                  04810057
           END-IF                                                       04820057
                                                                        04830057
           ELSE                                                         04840057
                                                                        04850057
               MOVE IMP-ERROR-DETAIL TO ERR2                            04860057
                                                                        04870057
           END-IF.                                                      04880057
                                                                        04890057
           IF NOV-NRO-CAJA > 0  AND NOV-NRO-CAJA < 352                  04900057
                                                                        04910057
SMR   *    MOVE NOV-NRO-CAJA TO  KEY-BOX                                04920062
SMR   *    DISPLAY NOV-NRO-CAJA                                         04930062
SMR   *    DISPLAY KEY-BOX                                              04940062
           PERFORM 4600I-SEARCH-BOX THRU                                04950062
                   4600F-SEARCH-BOX                                     04960062
                                                                        04970057
           IF WS-NOT-FOUND                                              04980057
              MOVE ERR14 TO ERR3                                        04990057
              SET WS-NOT-VALID TO TRUE                                  05000057
           END-IF                                                       05010057
                                                                        05020057
           ELSE                                                         05030057
                                                                        05040057
             SET WS-NOT-VALID TO TRUE                                   05050057
             MOVE 'DI' TO ERR10                                         05060057
             MOVE IMP-ERROR-DETAIL2  TO ERR3                            05070057
                                                                        05080057
           END-IF.                                                      05090057
                                                                        05100057
           IF NOV-NRO-CTA IS NOT NUMERIC OR NOV-NRO-CTA < 0             05110057
              MOVE 'DI' TO ERR4                                         05120057
              SET WS-NOT-VALID TO TRUE                                  05130057
           END-IF.                                                      05140057
                                                                        05150057
           IF NOV-AUT-TDOC IS NOT EQUAL TO ('DU' AND 'PA' AND 'PE'      05160081
                                            AND '  ')                   05161081
               MOVE 'DI' TO ERR11                                       05170057
               SET WS-NOT-VALID TO TRUE                                 05180057
           END-IF.                                                      05190057
                                                                        05200057
           IF (NOV-AUT-NDOC IS NOT NUMERIC) OR                          05210057
              (NOV-AUT-NDOC < 0)                                        05220057
               MOVE 'DI' TO ERR12                                       05230057
               SET WS-NOT-VALID TO TRUE                                 05240057
           END-IF.                                                      05250057
                                                                        05260057
           IF ERR11 IS EQUAL TO 'DI' OR ERR12 IS EQUAL TO 'DI'          05270057
               SET WS-SEARCH-NOK TO TRUE                                05280057
           END-IF.                                                      05290057
                                                                        05300057
           IF WS-SEARCH-OK                                              05310057
SMR   *        MOVE NOV-AUT-TDOC TO KEY-TIPDOC                          05320062
SMR   *        MOVE NOV-AUT-NDOC TO KEY-NRODOC                          05330062
                                                                        05340057
           PERFORM 4500I-SEARCH-CUST THRU                               05350062
                   4500F-SEARCH-CUST                                    05360062
                                                                        05370057
           IF WS-NOT-FOUND                                              05380057
              MOVE ERR13 TO ERR5                                        05390057
              SET WS-NOT-VALID TO TRUE                                  05400057
           END-IF                                                       05410057
                                                                        05420057
           ELSE                                                         05430057
                                                                        05440057
           IF NOV-AUT-TDOC IS EQUAL TO SPACES AND                       05450057
               NOV-AUT-NDOC IS EQUAL TO SPACES                          05460057
              MOVE SPACES TO ERR11                                      05470057
              MOVE SPACES TO ERR12                                      05480057
           END-IF                                                       05490057
                                                                        05500057
           MOVE IMP-ERROR-DETAIL3 TO ERR5                               05510057
                                                                        05520057
           END-IF.                                                      05530057
                                                                        05540057
           IF NOV-PORC-BONIF-COMI IS > 100 OR                           05550057
              NOV-PORC-BONIF-COMI IS < 0                                05560057
              MOVE 'DI' TO ERR6                                         05570057
               SET WS-NOT-VALID TO TRUE                                 05580057
           END-IF.                                                      05590057
                                                                        05600057
           PERFORM 7000I-CURR-DATE THRU                                 05610057
                   7000F-CURR-DATE                                      05620057
                                                                        05630057
           IF RETURN-CODE IS EQUAL TO 05                                05640057
             MOVE 'DI' TO ERR7                                          05650057
             SET WS-NOT-VALID TO TRUE                                   05660057
           END-IF.                                                      05670057
                                                                        05680057
           IF WS-VALID                                                  05690057
                                                                        05700057
              PERFORM 7200I-WRITE-MASTER THRU                           05710057
                      7200F-WRITE-MASTER                                05720057
                                                                        05730057
              PERFORM 6100I-WRITE-RIGHT THRU                            05740057
                      6100F-WRITE-RIGHT                                 05750057
                                                                        05760057
            ELSE                                                        05770057
                                                                        05780057
              PERFORM 6000I-WRITE-WRONG THRU                            05790057
                   6000F-WRITE-WRONG                                    05800057
                                                                        05810057
           END-IF.                                                      05820057
                                                                        05830057
       2200F-CREATE. EXIT.                                              05840057
                                                                        05850057
                                                                        05860057
       2300I-UPDATE.                                                    05870057
                                                                        05880057
           IF NOV-TIP-DOC IS NOT EQUAL TO ('DU' AND 'PA' AND 'PE')      05890057
              MOVE 'DI' TO ERR8                                         05900057
              SET WS-NOT-VALID TO TRUE                                  05910057
           END-IF.                                                      05920057
                                                                        05930057
           IF (NOV-NRO-DOC IS NOT NUMERIC) OR                           05940057
              (NOV-NRO-DOC < 0)                                         05950057
              MOVE 'DI' TO ERR9                                         05960057
              SET WS-NOT-VALID TO TRUE                                  05970057
           END-IF.                                                      05980057
                                                                        05990057
           IF ERR8 IS EQUAL TO 'DI' OR ERR9 IS EQUAL TO 'DI'            06000057
               MOVE IMP-ERROR-DETAIL TO ERR2                            06010057
           END-IF.                                                      06020057
                                                                        06030057
           IF NOV-NRO-CAJA > 0  AND NOV-NRO-CAJA < 352                  06040057
                CONTINUE                                                06050057
           ELSE                                                         06060057
               SET WS-NOT-VALID TO TRUE                                 06070057
               MOVE 'DI' TO ERR10                                       06080057
               MOVE IMP-ERROR-DETAIL2 TO ERR3                           06090057
           END-IF.                                                      06100057
                                                                        06110057
           IF NOV-NRO-CTA IS NOT NUMERIC OR NOV-NRO-CTA < 0             06120057
              MOVE 'DI' TO ERR4                                         06130057
              SET WS-NOT-VALID TO TRUE                                  06140057
           END-IF.                                                      06150057
                                                                        06160057
           IF NOV-AUT-TDOC IS NOT EQUAL TO ('DU' AND 'PA' AND 'PE')     06170057
              MOVE 'DI' TO ERR11                                        06180057
              SET WS-NOT-VALID TO TRUE                                  06190057
           END-IF.                                                      06200057
                                                                        06210057
           IF (NOV-AUT-NDOC IS NOT NUMERIC) OR                          06220057
             (NOV-AUT-NDOC < 0)                                         06230057
             MOVE 'DI' TO ERR12                                         06240057
             SET WS-NOT-VALID TO TRUE                                   06250057
           END-IF.                                                      06260057
                                                                        06270057
           IF ERR11 IS EQUAL TO 'DI' OR ERR12 IS EQUAL TO 'DI'          06280057
             SET WS-SEARCH-NOK TO TRUE                                  06290057
           END-IF.                                                      06300057
                                                                        06310057
           IF WS-SEARCH-OK                                              06320057
SMR   *       MOVE NOV-AUT-TDOC TO KEY-TIPDOC                           06330062
SMR   *       MOVE NOV-AUT-NDOC TO KEY-NRODOC                           06340062
                                                                        06350057
              PERFORM 4500I-SEARCH-CUST THRU                            06360062
                   4500F-SEARCH-CUST                                    06370062
                                                                        06380057
           IF WS-NOT-FOUND                                              06390057
              MOVE ERR13 TO ERR5                                        06400057
              SET WS-NOT-VALID TO TRUE                                  06410057
           END-IF                                                       06420057
                                                                        06430057
           ELSE                                                         06440057
                                                                        06450057
           IF NOV-AUT-TDOC IS EQUAL TO SPACES AND                       06460057
               NOV-AUT-NDOC IS EQUAL TO SPACES                          06470057
              MOVE SPACES TO ERR11                                      06480057
              MOVE SPACES TO ERR12                                      06490057
           END-IF                                                       06500057
                                                                        06510057
           MOVE IMP-ERROR-DETAIL3 TO ERR5                               06520057
                                                                        06530057
           END-IF.                                                      06540057
                                                                        06550057
           IF NOV-PORC-BONIF-COMI IS > 100 OR                           06560057
               NOV-PORC-BONIF-COMI IS < 0                               06570057
               MOVE 'DI' TO ERR6                                        06580057
               SET WS-NOT-VALID TO TRUE                                 06590057
            END-IF.                                                     06600057
                                                                        06610057
           IF WS-VALID                                                  06620057
SMR   *       MOVE NOV-TIP-DOC  TO  KEY-REL-TIPDOC                      06630062
SMR   *       MOVE NOV-NRO-DOC  TO  KEY-REL-NRODOC                      06640062
SMR   *        MOVE NOV-NRO-CAJA TO  KEY-REL-NROBOX                     06650062
                                                                        06660057
              PERFORM 4700I-SEARCH-REL THRU                             06670062
                  4700F-SEARCH-REL                                      06680062
                                                                        06690057
              IF WS-FOUND                                               06700057
                  PERFORM 7200I-WRITE-MASTER THRU                       06710057
                          7200F-WRITE-MASTER                            06720057
              ELSE                                                      06730057
                PERFORM 6300I-WRITE-NOTFOUND THRU                       06740057
                      6300F-WRITE-NOTFOUND                              06750057
              END-IF                                                    06760057
           ELSE                                                         06770057
               PERFORM 6000I-WRITE-WRONG THRU                           06780057
                       6000F-WRITE-WRONG                                06790057
           END-IF.                                                      06800057
                                                                        06810057
       2300F-UPDATE. EXIT.                                              06820057
                                                                        06830057
                                                                        06840057
       2400I-DELETE.                                                    06850057
                                                                        06860057
           IF NOV-TIP-DOC IS NOT EQUAL TO ('DU' AND 'PA' AND 'PE')      06870057
              MOVE 'DI' TO ERR8                                         06880057
              SET WS-NOT-VALID TO TRUE                                  06890057
           END-IF.                                                      06900057
                                                                        06910057
           IF (NOV-NRO-DOC IS NOT NUMERIC) OR                           06920057
              (NOV-NRO-DOC < 0)                                         06930057
              MOVE 'DI' TO ERR9                                         06940057
              SET WS-NOT-VALID TO TRUE                                  06950057
           END-IF.                                                      06960057
                                                                        06970057
           IF ERR8 IS EQUAL TO 'DI' OR ERR9 IS EQUAL TO 'DI'            06980057
               MOVE IMP-ERROR-DETAIL TO ERR2                            06990057
           END-IF.                                                      07000057
                                                                        07010057
           IF NOV-NRO-CAJA > 0  AND NOV-NRO-CAJA < 352                  07020057
                CONTINUE                                                07030057
           ELSE                                                         07040057
               SET WS-NOT-VALID TO TRUE                                 07050057
               MOVE 'DI' TO ERR10                                       07060057
               MOVE IMP-ERROR-DETAIL2 TO ERR3                           07070057
           END-IF.                                                      07080057
                                                                        07090057
           PERFORM 7000I-CURR-DATE THRU                                 07100057
               7000F-CURR-DATE                                          07110057
                                                                        07120057
           IF RETURN-CODE IS EQUAL TO 05                                07130057
             MOVE 'DI' TO ERR7                                          07140057
             SET WS-NOT-VALID TO TRUE                                   07150057
           END-IF.                                                      07160057
                                                                        07170057
           IF WS-VALID                                                  07180057
SMR   *        MOVE NOV-TIP-DOC  TO  KEY-REL-TIPDOC                     07190062
SMR   *        MOVE NOV-NRO-DOC  TO  KEY-REL-NRODOC                     07200062
SMR   *        MOVE NOV-NRO-CAJA TO  KEY-REL-NROBOX                     07210062
                                                                        07220057
               PERFORM 4700I-SEARCH-REL THRU                            07230062
                       4700F-SEARCH-REL                                 07240062
                                                                        07250057
               IF WS-FOUND                                              07260057
SMR   *           MOVE NOV-NRO-CAJA TO NRO-BOX                          07270062
                  PERFORM 4600I-SEARCH-BOX THRU                         07280062
                          4600F-SEARCH-BOX                              07290062
                                                                        07300057
                  PERFORM 7200I-WRITE-MASTER THRU                       07310057
                          7200F-WRITE-MASTER                            07320057
                                                                        07330057
                 PERFORM 6100I-WRITE-RIGHT THRU                         07340057
                         6100F-WRITE-RIGHT                              07350057
                                                                        07360057
               ELSE                                                     07370057
                 PERFORM 6300I-WRITE-NOTFOUND THRU                      07380057
                         6300F-WRITE-NOTFOUND                           07390057
                                                                        07400057
               END-IF                                                   07410057
                                                                        07420057
           ELSE                                                         07430057
                                                                        07440057
                PERFORM 6000I-WRITE-WRONG THRU                          07450057
                        6000F-WRITE-WRONG                               07460057
                                                                        07470057
           END-IF.                                                      07480057
                                                                        07490057
       2400F-DELETE. EXIT.                                              07500057
                                                                        07510057
                                                                        07520057
       4500I-SEARCH-CUST.                                               07530062
                                                                        07531060
SMR   * NO SE LEE EL ARCHIVO ALU0054.CLIENTE.KSDS.VSAM                  07540060
      * PARA BUSCAR AL CLIENTE                                          07541060
SMR   *    READ CLIENTE INTO REG-CLIENTE.                               07550060
                                                                        07560057
SMR   *    EVALUATE WS-FS-CLI                                           07570060
SMR   *      WHEN 00                                                    07580060
SMR   *         SET WS-FOUND TO TRUE                                    07590060
SMR   *      WHEN 23                                                    07600060
SMR   *         SET WS-NOT-FOUND TO TRUE                                07610060
SMR   *     WHEN OTHER                                                  07620060
SMR   *         DISPLAY "* ERROR EN READ CLIENTE = " WS-FS-CLI          07630060
SMR   *         MOVE 9999 TO RETURN-CODE                                07640060
SMR   *          SET WS-EOF TO TRUE                                     07650060
SMR   *    END-EVALUATE.                                                07660060
                                                                        07661060
      * SE HACE SELECT A LA TABLA  ALU0054.CSCLIENT PARA                07670060
      * RECUPERAR SI ES CLIENTE O NO DEL BANCO                          07671062
                                                                        07671160
SMR        EXEC SQL                                                     07672060
                                                                        07672160
SMR          SELECT  CS_CLI_TDOC,CS_CLI_NDOC                            07672261
                                                                        07672660
SMR          INTO :WS-CS-CLI-TDOC,                                      07672761
SMR               :WS-CS-CLI-NDOC                                       07672861
                                                                        07673160
SMR          FROM ALU0054.CSCLIENT                                      07673262
SMR          WHERE CS_CLI_TDOC  = :WS-TIPDOC AND                        07673362
SMR                CS_CLI_NDOC  = :WS-NRODOC                            07673467
                                                                        07673561
SMR        END-EXEC.                                                    07674061
                                                                        07674160
SMR        MOVE SQLCODE  TO WS-SQLCODE                                  07674262
                                                                        07674360
SMR        EVALUATE TRUE                                                07674462
                                                                        07674560
SMR        WHEN SQLCODE EQUAL ZEROS                                     07674662
                                                                        07674760
SMR             SET WS-FOUND TO TRUE                                    07674862
                                                                        07674960
SMR        WHEN SQLCODE EQUAL +100                                      07675862
                                                                        07675960
SMR             SET WS-NOT-FOUND TO TRUE                                07676162
SMR             DISPLAY 'NO SE HALLO EL CLIENTE ' WS-TIPDOC WS-NRODOC   07676262
                                                                        07676360
                                                                        07676560
SMR         WHEN OTHER                                                  07676662
                                                                        07676760
SMR              MOVE SQLCODE  TO WS-SQLCODE                            07676862
SMR              DISPLAY 'ERROR SEARCH CLIENTE '   WS-SQLCODE           07676962
SMR              SET WS-EOF TO TRUE                                     07677062
                                                                        07677160
SMR         END-EVALUATE.                                               07677262
                                                                        07678060
       4500F-SEARCH-CUST. EXIT.                                         07680062
                                                                        07690057
                                                                        07700057
       4600I-SEARCH-BOX.                                                07710062
SMR   * NO SE LEE EL ARCHIVO ALU0054.CAJAS.KSDS.VSAM                    07721062
SMR   * PARA BUSCAR SI LA CAJA ESTA LIBRE U OCUPADA                     07722062
                                                                        07730057
SMR   *   READ CAJA INTO CS-CAJA.                                       07740062
      *              DISPLAY CS-CAJA                                    07750062
                                                                        07760057
 SMR  *    EVALUATE WS-FS-BOX                                           07770062
 SMR  *        WHEN 00                                                  07780062
 SMR  *          IF CS-MARCA-ACTIVA IS EQUAL TO 'L'                     07790067
 SMR  *             SET WS-FOUND TO TRUE                                07800062
 SMR  *           ELSE                                                  07810062
 SMR  *              SET WS-NOT-FOUND TO TRUE                           07820062
 SMR  *           END-IF                                                07830062
 SMR  *        WHEN 23                                                  07840062
 SMR  *           DISPLAY 'REGISTRO NO ENCONTRADO'                      07850062
 SMR  *        WHEN OTHER                                               07860062
 SMR  *           DISPLAY "* ERROR EN READ CAJAS = " WS-FS-BOX          07870062
 SMR  *         MOVE 9999 TO RETURN-CODE                                07880062
 SMR  *          SET WS-EOF TO TRUE                                     07890062
 SMR  *    END-EVALUATE.                                                07900062
                                                                        07901062
 SMR  * SE ACCEDE A LA TABLA ALU0054.CSMAES PARA VER SI LA CAJA         07901162
 SMR  * ESTA LIBRE U OCUPADA                                            07901262
                                                                        07901362
 SMR       EXEC SQL                                                     07902062
                                                                        07903062
 SMR         SELECT CS_NRO_CAJA,                                        07904062
 SMR                CS_TIP_CAJA,                                        07905062
 SMR                CS_MARCA_ACTIVA,                                    07906062
 SMR                CS_ID_LLAVE                                        A07907062
                                                                        07908062
 SMR         INTO :MA-CS-NRO-CAJA,                                      07909067
 SMR              :MA-CS-TIP-CAJA,                                      07909167
 SMR              :MA-CS-MARCA-ACTIVA,                                  07909267
 SMR              :MA-CS-ID-LLAVE                                       07909367
                                                                        07909462
 SMR         FROM ALU0054.CSMAES                                        07909562
 SMR         WHERE CS_NRO_CAJA = :WS-NROCAJA                            07909662
                                                                        07909762
 SMR       END-EXEC.                                                    07909862
                                                                        07909962
 SMR       MOVE SQLCODE  TO WS-SQLCODE                                  07910062
                                                                        07910162
 SMR       EVALUATE TRUE                                                07910262
                                                                        07910362
 SMR       WHEN SQLCODE EQUAL ZEROS                                     07910462
                                                                        07910562
 SMR            IF MA-CS-MARCA-ACTIVA IS EQUAL TO 'L'                   07910667
                                                                        07910762
 SMR               SET WS-FOUND TO TRUE                                 07910862
                                                                        07910962
 SMR            ELSE                                                    07911062
                                                                        07911162
 SMR               SET WS-NOT-FOUND TO TRUE                             07911262
                                                                        07911362
 SMR            END-IF                                                  07911462
                                                                        07911562
 SMR       WHEN SQLCODE EQUAL +100                                      07911662
                                                                        07911762
 SMR  *         SET WS-NOT-FOUND TO TRUE                                07911862
                                                                        07911962
 SMR            DISPLAY 'CAJA NO ENCONTRADA ' MA-CS-NRO-CAJA            07912067
                                                                        07912162
 SMR  *         SET WS-EOF TO TRUE                                      07912262
                                                                        07912362
 SMR        WHEN OTHER                                                  07912462
                                                                        07912562
 SMR             MOVE SQLCODE  TO WS-SQLCODE                            07912662
 SMR             DISPLAY 'ERROR SEARCH CAJA '   WS-SQLCODE              07912762
 SMR             SET WS-EOF TO TRUE                                     07912862
                                                                        07912962
 SMR        END-EVALUATE.                                               07913062
       4600F-SEARCH-BOX. EXIT.                                          07914062
                                                                        07920057
                                                                        07930057
       4700I-SEARCH-REL.                                                07940062
                                                                        07950057
SMR   * NO SE LEE EL ARCHIVO ALU0054.RELACION.KSDS.VSAM                 07951062
SMR   * PARA BUSCAR SI LA RELACION CLIENTE/CAJA EXISTE O NO             07952062
SMR   *    READ RELACION INTO CR-RELA.                                  07960062
SMR                                                                     07970062
SMR   *    EVALUATE WS-FS-RELA                                          07980062
SMR   *        WHEN 00                                                  07990062
SMR   *              SET WS-FOUND TO TRUE                               08000062
SMR                                                                     08010062
SMR   *        WHEN 23                                                  08020062
SMR   *              SET WS-NOT-FOUND TO TRUE                           08030062
SMR   *        WHEN OTHER                                               08040062
SMR   *           DISPLAY "* ERROR EN READ RELAC = " WS-FS-RELA         08050062
SMR   *         MOVE 9999 TO RETURN-CODE                                08060062
SMR   *          SET WS-EOF TO TRUE                                     08070062
SMR   *    END-EVALUATE.                                                08080062
                                                                        08080164
            EXEC SQL                                                    08080262
SMR          SELECT CS_TIP_DOC,                                         08081062
SMR                 CS_NRO_DOC,                                         08082062
SMR                 CS_NRO_CAJA,                                        08083062
SMR                 CS_TIP_CUENTA,                                      08084062
SMR                 CS_NRO_CUENTA,                                      08085062
SMR                 CS_TIP_DOC_AUT,                                     08086062
SMR                 CS_NRO_DOC_AUT,                                     08087062
SMR                 CS_POR_BONIF_COMI,                                  08088062
SMR                 CS_FEC_ALTA                                         08089062
                                                                        08089171
                                                                        08089262
SMR          INTO :AL-CS-TIP-DOC,                                       08089364
SMR               :AL-CS-NRO-DOC,                                       08089464
SMR               :AL-CS-NRO-CAJA,                                      08089564
SMR               :AL-CS-TIP-CUENTA,                                    08089664
SMR               :AL-CS-NRO-CUENTA,                                    08089764
SMR               :AL-CS-TIP-DOC-AUT,                                   08089864
SMR               :AL-CS-NRO-DOC-AUT,                                   08089964
SMR               :AL-CS-POR-BONIF-COMI,                                08090064
SMR               :AL-CS-FEC-ALTA                                       08090164
                                                                        08090262
SMR          FROM ALU0054.CSALTER                                       08090364
SMR          WHERE CS_TIP_DOC   = :WS-TIPDOC AND                        08090462
SMR                CS_NRO_DOC   = :WS-NRODOC AND                        08090562
SMR                CS_NRO_CAJA  = :WS-NROCAJA                           08090662
                                                                        08090762
SMR        END-EXEC.                                                    08090862
                                                                        08090962
SMR        MOVE SQLCODE  TO WS-SQLCODE                                  08091064
                                                                        08091162
SMR        EVALUATE TRUE                                                08091264
                                                                        08091362
SMR        WHEN SQLCODE EQUAL ZEROS                                     08091464
                                                                        08091562
SMR                  SET WS-FOUND TO TRUE                               08091664
                                                                        08091762
SMR          WHEN SQLCODE EQUAL +100                                    08091864
                                                                        08091962
SMR            SET WS-NOT-FOUND TO TRUE                                 08092064
                                                                        08092162
SMR             DISPLAY 'RELACION NO ENCONTRADA '                       08092264
                                                                        08092362
SMR        WHEN OTHER                                                   08092464
                                                                        08092562
SMR              MOVE SQLCODE  TO WS-SQLCODE                            08092664
SMR              DISPLAY 'ERROR SEARCH RELACION         = ' WS-SQLCODE  08092764
SMR              SET WS-EOF TO TRUE                                     08092864
                                                                        08092962
SMR         END-EVALUATE.                                               08093064
                                                                        08093164
       4700F-SEARCH-REL. EXIT.                                          08094062
                                                                        08100057
                                                                        08110057
       6000I-WRITE-WRONG.                                               08120057
                                                                        08130057
           WRITE REG-LISTA FROM IMP-ERROR-LINE AFTER 1                  08140057
                                                                        08150057
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          08160057
                DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LISTA      08170057
                SET WS-EOF TO TRUE                                      08180057
           END-IF.                                                      08190057
                                                                        08200057
           ADD 1 TO WS-COUNT-LINE.                                      08210057
                                                                        08220057
              INITIALIZE IMP-ERROR-LINE.                                08230057
              INITIALIZE IMP-ERROR-DETAIL.                              08240057
              INITIALIZE IMP-ERROR-DETAIL2.                             08250057
              INITIALIZE IMP-ERROR-DETAIL3.                             08260057
       6000F-WRITE-WRONG. EXIT.                                         08270057
                                                                        08280057
                                                                        08290057
       6100I-WRITE-RIGHT.                                               08300057
                                                                        08310057
           WRITE REG-LISTA FROM IMP-RIGHT-LINE AFTER 1                  08320057
                                                                        08330057
             IF WS-FS-LISTA IS NOT EQUAL TO '00'                        08340057
                DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LISTA      08350057
                SET WS-EOF TO TRUE                                      08360057
             END-IF.                                                    08370057
             ADD 1 TO WS-COUNT-LINE.                                    08380057
       6100F-WRITE-RIGHT. EXIT.                                         08390057
                                                                        08400057
                                                                        08410057
       6150I-WRITE-NOCHANGE.                                            08420057
                                                                        08430057
             WRITE REG-LISTA FROM IMP-NOCHANGE-LINE AFTER 1             08440057
                                                                        08450057
             IF WS-FS-LISTA IS NOT EQUAL TO '00'                        08460057
                                                                        08470057
                DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LISTA      08480057
                SET WS-EOF TO TRUE                                      08490057
              END-IF.                                                   08500057
              ADD 1 TO WS-COUNT-LINE.                                   08510057
       6150F-WRITE-NOCHANGE. EXIT.                                      08520057
                                                                        08530057
                                                                        08540057
       6200I-MOVE-DETAIL.                                               08550057
                                                                        08560057
           MOVE NOV-TIPO-NOVEDAD    TO IMP-TIPNOV                       08570057
           MOVE NOV-TIP-DOC         TO IMP-TDOC-TIT                     08580057
           MOVE NOV-NRO-DOC         TO IMP-NDOC-TIT                     08590057
           MOVE NOV-NRO-CAJA        TO IMP-NRO-CAJA                     08600057
           MOVE NOV-NRO-CTA         TO IMP-NRO-CUENTA                   08610057
           MOVE NOV-AUT-TDOC        TO IMP-TDOC-AUT                     08620057
           MOVE NOV-AUT-NDOC        TO IMP-NDOC-AUT                     08630057
           MOVE NOV-PORC-BONIF-COMI TO IMP-BONIF                        08640057
           MOVE NOV-FECHA           TO IMP-FEC-NOV.                     08650057
                                                                        08660057
       6200F-MOVE-DETAIL. EXIT.                                         08670057
                                                                        08680057
                                                                        08690057
       6250I-PRINT-DETAIL.                                              08700057
                                                                        08710057
           IF WS-COUNT-LINE GREATER THAN 64 THEN                        08720057
                                                                        08730057
              PERFORM 6500I-PRINT-TITLE THRU                            08740057
                      6500F-PRINT-TITLE                                 08750057
                                                                        08760057
           END-IF.                                                      08770057
                                                                        08780057
           WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1                 08790057
                                                                        08800057
           IF WS-FS-LISTA IS NOT EQUAL "00"                             08810057
              DISPLAY "ERROR EN WRITE LISTADO: "  WS-FS-LISTA           08820057
              SET WS-EOF TO TRUE                                        08830057
                                                                        08840057
           END-IF.                                                      08850000
                                                                        08860057
           ADD 1 TO WS-COUNT-LINE.                                      08870057
                                                                        08880057
           WRITE REG-LISTA FROM IMP-DETAIL-NOV AFTER 1                  08890057
           IF WS-FS-LISTA IS NOT EQUAL "00"                             08900057
              DISPLAY "ERROR EN WRITE LISTADO: "  WS-FS-LISTA           08910057
              SET WS-EOF TO TRUE                                        08920057
                                                                        08930057
           END-IF.                                                      08940000
                                                                        08950057
           ADD 1 TO WS-COUNT-LINE.                                      08960057
                                                                        08970057
       6250F-PRINT-DETAIL. EXIT.                                        08980057
                                                                        08990057
                                                                        09000057
       6300I-WRITE-NOTFOUND.                                            09010057
                                                                        09020057
             WRITE REG-LISTA FROM ERR15 AFTER 1                         09030057
                                                                        09040057
             IF WS-FS-LISTA IS NOT EQUAL TO '00'                        09050057
                                                                        09060057
                DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LISTA      09070057
                SET WS-EOF TO TRUE                                      09080057
              END-IF.                                                   09090057
              ADD 1 TO WS-COUNT-LINE.                                   09100057
       6300F-WRITE-NOTFOUND. EXIT.                                      09110057
                                                                        09120057
                                                                        09130057
       6400I-ERROR-NOV.                                                 09140057
                                                                        09150057
           WRITE REG-LISTA FROM ERR16 AFTER 1                           09160057
                                                                        09170057
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          09180057
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LISTA        09190057
              SET WS-EOF TO TRUE                                        09200057
           END-IF.                                                      09210057
                                                                        09220057
           ADD 1 TO WS-COUNT-LINE.                                      09230057
                                                                        09240057
       6400F-ERROR-NOV. EXIT.                                           09250057
                                                                        09260057
                                                                        09270057
       6450I-ERROR-EMPTY.                                               09280057
                                                                        09290057
           WRITE REG-LISTA FROM ERR17 AFTER 1                           09300057
                                                                        09310057
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          09320057
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LISTA        09330057
              SET WS-EOF TO TRUE                                        09340057
           END-IF.                                                      09350057
                                                                        09360057
           ADD 1 TO WS-COUNT-LINE.                                      09370057
                                                                        09380057
       6450F-ERROR-EMPTY. EXIT.                                         09390057
                                                                        09400057
                                                                        09410057
       6500I-PRINT-TITLE.                                               09420057
                                                                        09421064
SMR   *    COPY TITIMP3.                                                09430064
           MOVE 5 TO WS-COUNT-LINE.                                     09431064
           MOVE WS-COUNT-PAGE TO WS-NRO-PAGE                            09432064
                                                                        09435064
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          09436064
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           09437064
              SET WS-EOF TO TRUE                                        09438064
           ELSE                                                         09439064
              WRITE REG-LISTA FROM WS-FILLED AFTER PAGE                 09439164
           END-IF.                                                      09439264
                                                                        09439364
                                                                        09439464
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          09439564
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           09439664
              SET WS-EOF TO TRUE                                        09439764
           ELSE                                                         09439864
              WRITE REG-LISTA FROM WS-TITLE-CENTRAL AFTER 1             09439964
                                                                        09440064
           END-IF.                                                      09440164
                                                                        09440264
                                                                        09440364
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          09440464
             DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA            09440564
              SET WS-EOF TO TRUE                                        09440664
           ELSE                                                         09440764
              WRITE REG-LISTA FROM WS-TITLE-SECOND AFTER 1              09440864
           END-IF.                                                      09440964
                                                                        09441064
                                                                        09441164
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          09441264
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           09441364
              SET WS-EOF TO TRUE                                        09441464
           ELSE                                                         09441564
              WRITE REG-LISTA FROM WS-FILLED AFTER 1                    09441664
           END-IF.                                                      09441764
                                                                        09441864
                                                                        09441964
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          09442064
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA           09442164
              SET WS-EOF TO TRUE                                        09442264
           ELSE                                                         09442364
              WRITE REG-LISTA FROM IMP-SUBTITLE AFTER 1                 09442464
           END-IF.                                                      09442564
                                                                        09442664
           ADD 1 TO WS-COUNT-PAGE.                                      09442764
                                                                        09442864
       6500F-PRINT-TITLE. EXIT.                                         09443057
                                                                        09450057
                                                                        09460057
       7000I-CURR-DATE.                                                 09470057
                                                                        09480057
           MOVE NOV-FECHA TO WS-CURR-DATE                               09490057
                                                                        09500057
           INITIALIZE LK-DATE.                                          09510057
           MOVE WS-CURR-YEAR  TO LK-YEAR                                09520057
           MOVE WS-CURR-MONTH TO LK-MONTH                               09530057
           MOVE WS-CURR-DAY   TO LK-DAY                                 09540057
                                                                        09550057
           CALL WS-PGMRUFEC USING LK-DATE.                              09560057
                                                                        09570057
       7000F-CURR-DATE. EXIT.                                           09580057
                                                                        09590057
                                                                        09600057
       7200I-WRITE-MASTER.                                              09610057
                                                                        09620057
      * VALIDA SI ES ALTA BAJA O MODIFICACION PARA ESCRIBIR EN BASE     09621067
      * DE DATOS DB2                                                    09622067
                                                                        09623067
           EVALUATE NOV-TIPO-NOVEDAD                                    09630057
                                                                        09630162
SMR   * SI LA NOVEDAD ES UN ALTA                                        09631062
           WHEN 'A'                                                     09640057
SMR             MOVE NOV-TIP-DOC         TO AL-CS-TIP-DOC               09721064
SMR             MOVE NOV-NRO-DOC         TO AL-CS-NRO-DOC               09722064
SMR             MOVE NOV-NRO-CAJA        TO AL-CS-NRO-CAJA              09723064
SMR             MOVE 1                   TO AL-CS-TIP-CUENTA            09724064
SMR             MOVE NOV-NRO-CTA         TO AL-CS-NRO-CUENTA            09725064
SMR             MOVE NOV-AUT-TDOC        TO AL-CS-TIP-DOC-AUT           09726064
SMR             MOVE NOV-AUT-NDOC        TO AL-CS-NRO-DOC-AUT           09727064
SMR             MOVE NOV-PORC-BONIF-COMI TO AL-CS-POR-BONIF-COMI        09728064
SMR             MOVE NOV-FECHA           TO IN-FECHA-NOV                09729062
SMR             MOVE IN-ANIO             TO IN-ANIO2                    09729162
SMR             MOVE IN-MES              TO IN-MES2                     09729262
SMR             MOVE IN-DIA              TO IN-DIA2                     09729362
SMR             MOVE IN-FECHA-NOV2       TO IN-FECHA                    09729462
SMR             MOVE IN-FECHA            TO AL-CS-FEC-ALTA              09729564
                                                                        09730057
SMR   * NO GRABA UN REGISTRO EN EL ARCHIVO ALU0054.RELACION.KSDS.VSAM   09731066
                                                                        09733062
SMR   *         WRITE REG-RELAC FROM CR-RELA                            09740062
                                                                        09750057
SMR   *         EVALUATE WS-FS-RELA                                     09760062
SMR   *            WHEN 00                                              09770062
SMR   *                MOVE 'O'            TO CS-MARCA-ACTIVA           09780067
SMR   *                REWRITE REG-BOX     FROM CS-CAJA                 09790062
SMR   *                EVALUATE WS-FS-BOX                               09800062
SMR   *                    WHEN 00                                      09810062
SMR   *                      CONTINUE                                   09820062
SMR   *                    WHEN OTHER                                   09830062
SMR   *                      DISPLAY 'ERR. GRABAR CAJA' WS-FS-BOX       09840062
SMR   *                END-EVALUATE                                     09850062
SMR   *             WHEN OTHER                                          09860062
SMR   *                 DISPLAY 'ERR GRABAR RELAC' WS-FS-RELA           09870062
SMR   *         END-EVALUATE                                            09880062
                                                                        09890057
SMR   * SINO QUE INSERTA UNA FILA EN LA TABLA CSALTER                   09890162
SMR             EXEC SQL                                                09891064
                                                                        09892062
SMR              INSERT INTO ALU0054.CSALTER(CS_TIP_DOC,                09893064
SMR                                          CS_NRO_DOC,                09894064
SMR                                          CS_NRO_CAJA,               09895064
SMR                                          CS_TIP_CUENTA,             09896064
SMR                                          CS_NRO_CUENTA,             09897064
SMR                                          CS_TIP_DOC_AUT,            09898064
SMR                                          CS_NRO_DOC_AUT,            09899064
SMR                                          CS_POR_BONIF_COMI,         09899164
SMR                                          CS_FEC_ALTA)               09899271
                                                                        09899462
SMR              VALUES                                                 09899564
                                                                        09899662
SMR                (:AL-CS-TIP-DOC,                                     09899764
SMR                 :AL-CS-NRO-DOC,                                     09899864
SMR                 :AL-CS-NRO-CAJA,                                    09899964
SMR                 :AL-CS-TIP-CUENTA,                                  09900064
SMR                 :AL-CS-NRO-CUENTA,                                  09900164
SMR                 :AL-CS-TIP-DOC-AUT,                                 09900264
SMR                 :AL-CS-NRO-DOC-AUT,                                 09900364
SMR                 :AL-CS-POR-BONIF-COMI,                              09900464
SMR                 :AL-CS-FEC-ALTA                                     09900564
SMR                 )                                                   09900664
                                                                        09900762
SMR             END-EXEC                                                09900864
                                                                        09900962
SMR             EVALUATE SQLCODE                                        09901064
                                                                        09901162
SMR             WHEN ZEROS                                              09901267
                   DISPLAY '***************DADO DE ALTA '               09901376
      * CAMBIA LA DISPONIBILIDAD DE LA CAJA DE SEGURIDAD                09901462
      * DE LIBRE A OCUPADA PORQUE ES UN ALTA RELACION CLIENTE/CAJA      09901563
                                                                        09901662
SMR                EXEC SQL                                             09901766
                                                                        09901862
SMR                UPDATE ALU0054.CSMAES                                09901966
SMR                SET CS_MARCA_ACTIVA = 'O'                            09902066
SMR                WHERE CS_NRO_CAJA   = :AL-CS-NRO-CAJA                09902166
                                                                        09902262
SMR                END-EXEC                                             09902366
                                                                        09902462
SMR                EVALUATE TRUE                                        09902566
                                                                        09902662
SMR                WHEN SQLCODE EQUAL ZEROS                             09902766
                        DISPLAY '9999999999 DADO DE ALTA'               09902877
SMR                     EXEC SQL COMMIT END-EXEC                        09902979
SMR                WHEN OTHER                                           09903066
SMR                     MOVE SQLCODE TO WS-SQLCODE                      09903166
SMR                     DISPLAY 'ERR. UPDATE CAJA' WS-SQLCODE           09903266
                       EXEC SQL                                         09903380
                         ROLLBACK                                       09903480
                       END-EXEC                                         09903580
                                                                        09903669
SMR                END-EVALUATE                                         09903766
                                                                        09903862
SMR                PERFORM 6100I-WRITE-RIGHT THRU                       09903966
SMR                        6100F-WRITE-RIGHT                            09904066
                                                                        09904162
SMR             WHEN  -803                                              09904266
SMR                PERFORM 7300I-WRITE-DUPLICATE THRU                   09904666
SMR                        7300F-WRITE-DUPLICATE                        09904766
                                                                        09904862
                    EXEC SQL                                            09904980
                      ROLLBACK                                          09905080
                    END-EXEC                                            09905180
SMR             WHEN OTHER                                              09905266
SMR              MOVE SQLCODE  TO WS-SQLCODE                            09905666
SMR              DISPLAY 'ERROR INSERT RELACION         = ' WS-SQLCODE  09905766
SMR              SET WS-EOF TO TRUE                                     09905871
                 EXEC SQL                                               09905980
                   ROLLBACK                                             09906180
                 END-EXEC                                               09906280
                                                                        09906362
SMR             END-EVALUATE                                            09906466
                                                                        09906563
      * SI LA NOVEDAD ES UNA BAJA                                       09906663
              WHEN 'B'                                                  09907057
SMR   *         MOVE NOV-TIP-DOC         TO KEY-REL-TIPDOC              09910065
SMR   *         MOVE NOV-NRO-DOC         TO KEY-REL-NRODOC              09920065
SMR   *         MOVE NOV-NRO-CAJA        TO KEY-REL-NROBOX              09930065
SMR   *         MOVE 'L'                 TO CS-MARCA-ACTIVA             09940067
SMR   *         MOVE NOV-TIP-DOC         TO CB-TIP-DOC                  09950065
SMR   *         MOVE NOV-NRO-DOC         TO CB-NRO-DOC                  09960065
SMR   *         MOVE NOV-NRO-CAJA        TO CB-NRO-CAJA                 09970065
SMR   *         MOVE NOV-NRO-CTA         TO CB-NRO-CTA                  09980065
SMR   *         MOVE NOV-AUT-TDOC        TO CB-AUT-TDOC                 09990065
SMR   *         MOVE NOV-AUT-NDOC        TO CB-AUT-NDOC                 10000065
SMR   *         MOVE NOV-PORC-BONIF-COMI TO CB-PORC-BONIF-COMI          10010065
SMR   *         MOVE CR-FECHA-ALTA       TO CB-FECHA-ALTA               10020065
SMR   *         MOVE NOV-FECHA           TO CB-FECHA-BAJA               10030065
                                                                        10030165
SMR             MOVE NOV-TIP-DOC          TO BA-CS-TIP-DOC              10031067
SMR             MOVE NOV-NRO-DOC          TO BA-CS-NRO-DOC              10032067
SMR             MOVE NOV-NRO-CAJA         TO BA-CS-NRO-CAJA             10033067
SMR             MOVE AL-CS-TIP-CUENTA     TO BA-CS-TIP-CTA              10034067
SMR             MOVE AL-CS-NRO-CUENTA     TO BA-CS-NRO-CTA              10035067
SMR             MOVE AL-CS-NRO-CUENTA     TO BA-CS-TIP-DOC-AUT          10036067
SMR             MOVE AL-CS-NRO-DOC-AUT    TO BA-CS-NRO-DOC-AUT          10037067
SMR             MOVE AL-CS-POR-BONIF-COMI TO BA-CS-PORC-BONIF-COMI      10038068
SMR             MOVE AL-CS-FEC-ALTA       TO BA-FECHA-ALTA              10039067
SMR             MOVE NOV-FECHA            TO IN-FECHA-NOV               10039167
SMR             MOVE IN-ANIO              TO IN-ANIO2                   10039267
SMR             MOVE IN-MES               TO IN-MES2                    10039367
SMR             MOVE IN-DIA               TO IN-DIA2                    10039467
SMR             MOVE IN-FECHA-NOV2        TO IN-FECHA                   10039567
SMR             MOVE IN-FECHA             TO BA-CS-FECHA-BAJA           10039668
                                                                        10040057
SMR   * NO BORRA UN REGISTRO DEL ARCHIVO ALU0054.RELACION.KSDS.VSAM     10041065
                                                                        10042065
SMR   *         DELETE RELACION RECORD                                  10050065
                                                                        10060057
SMR   *         EVALUATE WS-FS-RELA                                     10070065
SMR   *             WHEN 00                                             10080065
                                                                        10081065
SMR   * TAMPOCO CAMBIA LA DISPONIBILIDAD DE LA CAJA EN EL ARCHIVO       10082065
SMR   * ALU0054.KSDS.VSAM                                               10083065
                                                                        10084065
SMR   *                 REWRITE REG-BOX  FROM CS-CAJA                   10090065
SMR   *                 EVALUATE WS-FS-BOX                              10100065
SMR   *                    WHEN 00                                      10110065
SMR   *                       CONTINUE                                  10120065
SMR   *                    WHEN OTHER                                   10130065
SMR   *                       DISPLAY 'ERR GRAB CAJA' WS-FS-BOX         10140065
SMR   *                   END-EVALUATE                                  10150065
                                                                        10160057
SMR   * TAMPOCO GRABA UN REGISTRO EN EL ARCHIVO ALU0054.BAJREL.KSDS.VSAM10161065
                                                                        10162065
SMR   *              WRITE REG-BJ-RELA FROM CB-RELA                     10170065
                                                                        10180057
SMR   *              EVALUATE WS-FS-BJRELA                              10190065
SMR   *                    WHEN 00                                      10200065
SMR   *                       CONTINUE                                  10210065
SMR   *                    WHEN OTHER                                   10220065
SMR   *                       DISPLAY 'ERR EN BAJA REL' WS-FS-BJRELA    10230065
SMR   *                 END-EVALUATE                                    10240065
SMR   *              WHEN OTHER                                         10250065
SMR   *                 DISPLAY 'ERR BORRAR REL' WS-FS-BJRELA           10260065
SMR   *             END-EVALUATE                                        10270065
      *                                                                 10280065
                                                                        10281065
SMR   * BUSCA TIPO DE CAJA EN TABLA ALU0054.CSMAES                      10282066
                                                                        10283066
SMR             EXEC SQL                                                10284066
                                                                        10285066
SMR             SELECT CS_TIP_CAJA                                      10286066
SMR             INTO   :MA-CS-TIP-CAJA                                  10287066
SMR             FROM ALU0054.CSMAES                                     10288066
SMR             WHERE CS_NRO_CAJA = :WS-NROCAJA                         10289066
                                                                        10289166
SMR             END-EXEC                                                10289266
                                                                        10289366
SMR              IF SQLCODE NOT EQUAL ZEROS                             10289466
SMR                 MOVE SQLCODE   TO WS-SQLCODE                        10289566
SMR                 DISPLAY '* ERROR SELECT CAJAS ' WS-SQLCODE          10289666
SMR                 SET WS-EOF TO TRUE                                  10289766
                                                                        10289866
SMR              ELSE                                                   10289966
                                                                        10290066
SMR                 MOVE MA-CS-TIP-CAJA TO BA-CS-TIPO                   10290166
                                                                        10290266
SMR              END-IF                                                 10290366
                                                                        10290466
SMR   * SE ELIMINA LA RELACION CLIENTE - CAJA DE SEGURIDAD EN           10290566
SMR   * TABLA ALU0054.CSALTER                                           10290666
                                                                        10290766
SMR             EXEC SQL                                                10290866
                                                                        10290966
SMR                DELETE FROM ALU0054.CSALTER                          10291066
                                                                        10291166
SMR                WHERE CS_TIP_DOC  = :WS-TIPDOC AND                   10291266
SMR                      CS_NRO_DOC  = :WS-NRODOC AND                   10291366
SMR                      CS_NRO_CAJA = :WS-NROCAJA                      10291466
                                                                        10291566
SMR             END-EXEC                                                10291666
                                                                        10291766
SMR             EVALUATE TRUE                                           10291866
                                                                        10291966
SMR             WHEN SQLCODE EQUAL ZEROS                                10292066
                                                                        10292166
SMR   * MODIFICA LA DISPONIBILIDAD DE LA CAJA DE SEGURIDAD              10292266
SMR   * EN LA TABLA ALU0054.CSMAES                                      10292366
                                                                        10292466
SMR                EXEC SQL                                             10292566
                                                                        10292666
SMR                UPDATE ALU0054.CSMAES                                10292766
SMR                SET CS_MARCA_ACTIVA = 'L'                            10292866
SMR                WHERE CS_NRO_CAJA   = :WS-NROCAJA                    10292966
                                                                        10293066
SMR                END-EXEC                                             10293166
                                                                        10293266
SMR                EVALUATE TRUE                                        10293366
                                                                        10293466
SMR                WHEN SQLCODE EQUAL ZEROS                             10293566
SMR                     CONTINUE                                        10293666
SMR                WHEN OTHER                                           10293766
SMR                     MOVE SQLCODE TO WS-SQLCODE                      10294266
SMR                     DISPLAY 'ERR. UPDATE CAJA' WS-SQLCODE           10294366
                       EXEC SQL                                         10294480
                         ROLLBACK                                       10294580
                       END-EXEC                                         10294680
                                                                        10294766
SMR                END-EVALUATE                                         10294866
                                                                        10294966
SMR   * INSERTA UNA FILA EN LA TABLA ALU0054.CSBAJAS                    10295066
SMR   * GENERA UN TIMESTAMP A PARTIR DE CURRENT-DATE                    10295169
                                                                        10295269
           MOVE FUNCTION CURRENT-DATE  TO WS-CURRENT-DATE-TIME          10295369
                                                                        10295469
           MOVE WS-CURRENT-DATE-YEAR   TO WS-TS-YYYY                    10295569
           MOVE WS-CURRENT-DATE-MONTH  TO WS-TS-MM                      10295669
           MOVE WS-CURRENT-DATE-DAY    TO WS-TS-DD                      10295769
           MOVE WS-CURRENT-TIME-HOUR   TO WS-TS-HH                      10295869
           MOVE WS-CURRENT-TIME-MINUTE TO WS-TS-MI                      10295969
           MOVE WS-CURRENT-TIME-SECOND TO WS-TS-SS                      10296069
           MOVE WS-CURRENT-TIME-MILLIS TO WS-TS-ML                      10296169
      *    MOVE WS-DIFF-FROM-GMT       TO WS-TS-DIFF                    10296269
      *    MOVE WS-CURRENT-DATE-TIME   TO BA-FECHA-LOG                  10296373
SMR        MOVE WS-TIMESTAMP TO BA-FECHA-LOG                            10296473
SMR                EXEC SQL                                             10296566
                                                                        10296666
SMR                 INSERT INTO ALU0054.CSBAJAS(CS_TIP_DOC,             10296769
SMR                                             CS_NRO_DOC,             10296869
SMR                                             CS_NRO_CAJA,            10296969
SMR                                             CS_FECHA_BAJA,          10297069
SMR                                             CS_TIPO,                10297169
SMR                                             CS_TIP_CTA,             10297269
SMR                                             CS_NRO_CTA,             10297369
SMR                                             CS_TIP_DOC_AUT,         10297469
SMR                                             CS_NRO_DOC_AUT,         10297569
SMR                                             CS_PORC_BONIF_COMI,     10297669
SMR                                             FECHA_ALTA, FECHA_LOG ) 10297769
                                                                        10297866
SMR                VALUES                                               10297966
                                                                        10298066
SMR                 (:BA-CS-TIP-DOC,                                    10298166
SMR                  :BA-CS-NRO-DOC,                                    10298266
SMR                  :BA-CS-NRO-CAJA,                                   10298366
SMR                  :BA-CS-FECHA-BAJA,                                 10298468
SMR                  :BA-CS-TIPO,                                       10298566
SMR                  :BA-CS-TIP-CTA,                                    10298666
SMR                  :BA-CS-NRO-CTA,                                    10298766
SMR                  :BA-CS-TIP-DOC-AUT,                                10298866
SMR                  :BA-CS-NRO-DOC-AUT,                                10298966
SMR                  :BA-CS-PORC-BONIF-COMI,                            10299067
SMR                  :BA-FECHA-ALTA,                                    10299169
SMR                  :BA-FECHA-LOG)                                     10299269
                                                                        10299366
SMR               END-EXEC                                              10299466
                                                                        10299566
SMR                EVALUATE TRUE                                        10299666
                                                                        10299766
SMR                WHEN SQLCODE EQUAL ZEROS                             10299866
SMR                     CONTINUE                                        10299966
SMR                WHEN OTHER                                           10300066
SMR                     MOVE SQLCODE TO WS-SQLCODE                      10300266
SMR                     DISPLAY 'ERROR INSERT BAJA RELACION' WS-SQLCODE 10300366
                        EXEC SQL                                        10300480
                        ROLLBACK                                        10300580
                        END-EXEC                                        10300680
SMR                END-EVALUATE                                         10300766
                                                                        10300866
SMR            WHEN OTHER                                               10300966
SMR              DISPLAY 'ERR DELETE REL' WS-SQLCODE                    10301166
                        EXEC SQL                                        10301280
                        ROLLBACK                                        10301380
                        END-EXEC                                        10301480
SMR            END-EVALUATE                                             10301566
                                                                        10301666
SMR   * SI LA NOVEDAD ES UNA MODIFICACIóN                               10301767
                                                                        10301867
               WHEN 'M'                                                 10301957
                                                                        10302067
SMR   * NO COMPARA LOS CAMPOS DEL REGISTRO CON VAR DCLGEN               10302167
                                                                        10302267
SMR   *           IF NOV-AUT-TDOC NOT EQUAL CR-AUT-TDOC OR              10303067
SMR   *              NOV-AUT-NDOC NOT EQUAL CR-AUT-NDOC                 10310067
SMR   *              MOVE NOV-AUT-TDOC TO CR-AUT-TDOC                   10320067
SMR   *              MOVE NOV-AUT-NDOC TO CR-AUT-NDOC                   10330067
SMR   *               SET WS-CHANGED TO TRUE                            10340067
SMR   *           END-IF                                                10350067
                                                                        10360057
SMR   *           IF NOV-PORC-BONIF-COMI NOT EQUAL CR-PORC-BONIF-COMI   10370067
SMR   *                 MOVE NOV-PORC-BONIF-COMI TO CR-PORC-BONIF-COMI  10380067
SMR   *                 SET WS-CHANGED TO TRUE                          10390067
SMR   *           END-IF                                                10400067
                                                                        10410057
SMR   *           IF NOV-NRO-CTA NOT EQUAL CR-NRO-CUENTA                10420067
SMR   *               MOVE NOV-NRO-CTA   TO CR-NRO-CUENTA               10430067
SMR   *               SET WS-CHANGED TO TRUE                            10440067
SMR   *           END-IF                                                10450067
                                                                        10460057
SMR   * SINO QUE COMPARA DCLGEN CON VAR DE WORKING                      10460167
                                                                        10460267
SMR               IF WS-AUT-TDOC NOT EQUAL AL-CS-TIP-DOC-AUT OR         10461068
SMR                  WS-AUT-NDOC NOT EQUAL AL-CS-NRO-DOC-AUT            10462068
SMR                  MOVE WS-AUT-TDOC TO AL-CS-TIP-DOC-AUT              10463068
SMR                  MOVE WS-AUT-NDOC TO AL-CS-NRO-DOC-AUT              10464068
SMR                   SET WS-CHANGED TO TRUE                            10465067
SMR               END-IF                                                10466067
                                                                        10467067
SMR               IF WS-BONIF IS NOT EQUAL AL-CS-POR-BONIF-COMI         10468068
SMR                    MOVE WS-BONIF TO AL-CS-POR-BONIF-COMI            10469068
SMR                     SET WS-CHANGED TO TRUE                          10469167
SMR               END-IF                                                10469267
                                                                        10469367
SMR               IF WS-NROCUENTA NOT EQUAL AL-CS-NRO-CUENTA            10469468
SMR                   MOVE WS-NROCUENTA   TO AL-CS-NRO-CUENTA           10469568
SMR                   SET WS-CHANGED TO TRUE                            10469667
SMR                END-IF                                               10469767
                                                                        10469867
SMR   * CONTROLA SI HUBO ALGUN CAMBIO PARA GRABAR EN ARCHIVO            10469967
SMR   * PERO NO SE GRABARA EN ARCHIVO SINO EN TABLA DB2                 10470067
                                                                        10470167
SMR   *            IF WS-CHANGED                                        10471067
SMR   *              REWRITE REG-RELAC FROM CR-RELA                     10480067
SMR   *              EVALUATE WS-FS-RELA                                10490067
SMR   *                 WHEN 00                                         10500067
SMR   *                    PERFORM 6100I-WRITE-RIGHT THRU               10510067
SMR   *                            6100F-WRITE-RIGHT                    10520067
SMR   *                 WHEN OTHER                                      10530067
SMR   *                    DISPLAY 'ERROR AL ACTUALIZAR' WS-FS-RELA     10540067
SMR   *                 END-EVALUATE                                    10550067
SMR   *            ELSE                                                 10560067
SMR   *                 PERFORM 6150I-WRITE-NOCHANGE THRU               10570067
SMR   *                         6150F-WRITE-NOCHANGE                    10580067
SMR   *            END-IF                                               10590067
                                                                        10591067
SMR   * CONTROLA SI HUBO ALGUN CAMBIO Y HACE UPDATE EN LA TABLA         10592067
SMR   * ALU0054.CSALTER                                                 10593067
                                                                        10593167
SMR                IF WS-CHANGED                                        10594067
                                                                        10595067
SMR                EXEC SQL                                             10596067
                                                                        10597067
SMR                UPDATE ALU0054.CSALTER                               10598067
SMR                SET CS_NRO_CUENTA     =  :WS-NROCUENTA,              10599067
SMR                    CS_TIP_DOC_AUT    =  :WS-AUT-TDOC,               10599167
SMR                    CS_NRO_DOC_AUT    =  :WS-AUT-NDOC,               10599267
SMR                    CS_POR_BONIF_COMI =  :WS-BONIF                   10599367
                                                                        10599467
SMR                WHERE CS_TIP_DOC  = :WS-TIPDOC AND                   10599567
SMR                      CS_NRO_DOC  = :WS-NRODOC  AND                  10599667
SMR                      CS_NRO_CAJA = :WS-NROCAJA                      10599767
SMR                                                                     10599867
SMR                END-EXEC                                             10599967
                                                                        10600067
SMR                EVALUATE TRUE                                        10600167
                                                                        10600267
SMR                WHEN SQLCODE EQUAL ZEROS                             10600367
SMR                     PERFORM 6100I-WRITE-RIGHT THRU                  10600467
SMR                             6100F-WRITE-RIGHT                       10600567
SMR                WHEN OTHER                                           10600667
SMR                     MOVE SQLCODE TO WS-SQLCODE                      10600867
SMR                     DISPLAY 'ERROR UPDATE CSRELAC' WS-SQLCODE       10600967
SMR                     SET WS-EOF TO TRUE                              10601067
                        EXEC SQL                                        10601180
                        ROLLBACK                                        10601280
                        END-EXEC                                        10601380
SMR                END-EVALUATE                                         10601467
                                                                        10601567
SMR                ELSE                                                 10601667
SMR                     PERFORM 6150I-WRITE-NOCHANGE THRU               10601767
SMR                             6150F-WRITE-NOCHANGE                    10601867
SMR                END-IF                                               10601967
                                                                        10602067
              END-EVALUATE.                                             10603067
                                                                        10610057
        7200F-WRITE-MASTER. EXIT.                                       10620057
                                                                        10630057
                                                                        10630167
        7300I-WRITE-DUPLICATE.                                          10631067
                                                                        10632067
           WRITE REG-LISTA FROM ERR18 AFTER 1                           10633067
                                                                        10634067
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                          10635067
                                                                        10636067
                DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LISTA      10637067
                SET WS-EOF TO TRUE                                      10638067
              END-IF                                                    10639067
              ADD 1 TO WS-COUNT-LINE.                                   10639167
                                                                        10639267
        7300F-WRITE-DUPLICATE. EXIT.                                    10639367
                                                                        10640057
                                                                        10641067
        9999I-END.                                                      10650057
                                                                        10660057
            CLOSE NOVEDAD.                                              10670057
                                                                        10680057
            IF WS-FS-NOV IS NOT EQUAL '00'                              10690057
               DISPLAY 'ERROR EN CLOSE NOVEDAD = ' WS-FS-NOV            10700057
               MOVE 9999 TO RETURN-CODE                                 10710057
               SET WS-EOF TO TRUE                                       10720057
            END-IF.                                                     10730057
                                                                        10740057
                                                                        10750057
SMR   * NO SE CIERRA EL ARCHIVO ALU0054.CAJAS.KSDS.VSAM                 10751067
SMR   * DADO QUE NO SE ABRIO                                            10752067
                                                                        10753067
SMR   *     CLOSE CAJA.                                                 10760067
                                                                        10770057
SMR   *     IF WS-FS-BOX IS NOT EQUAL '00'                              10780067
SMR   *        DISPLAY 'ERROR EN CLOSE NOVEDAD = ' WS-FS-BOX            10790067
SMR   *        MOVE 9999 TO RETURN-CODE                                 10800067
SMR   *        SET WS-EOF TO TRUE                                       10810067
SMR   *     END-IF.                                                     10820067
                                                                        10830057
                                                                        10840057
SMR   * NO SE CIERRA EL ARCHIVO ALU0054.CLIENTE.KSDS.VSAM               10841067
SMR   * DADO QUE NO SE ABRIO                                            10842067
                                                                        10843067
SMR   *     CLOSE CLIENTE.                                              10850067
                                                                        10860057
SMR   *     IF WS-FS-CLI IS NOT EQUAL '00'                              10870067
SMR   *        DISPLAY 'ERROR EN CLOSE NOVEDAD = ' WS-FS-CLI            10880067
SMR   *        MOVE 9999 TO RETURN-CODE                                 10890067
SMR   *        SET WS-EOF TO TRUE                                       10900067
SMR   *     END-IF.                                                     10910067
                                                                        10920057
                                                                        10930057
SMR   * NO SE CIERRA EL ARCHIVO ALU0054.RELACION.KSDS.VSAM              10931067
SMR   * DADO QUE NO SE ABRIO                                            10932067
                                                                        10933067
SMR   *     CLOSE RELACION.                                             10940067
                                                                        10950057
SMR   *     IF WS-FS-RELA IS NOT EQUAL '00'                             10960067
SMR   *        DISPLAY 'ERROR EN CLOSE NOVEDAD = ' WS-FS-RELA           10970067
SMR   *        MOVE 9999 TO RETURN-CODE                                 10980067
SMR   *        SET WS-EOF TO TRUE                                       10990067
SMR   *     END-IF.                                                     11000067
                                                                        11010057
                                                                        11020057
SMR   * NO SE CIERRA EL ARCHIVO ALU0054.BAJREL.KSDS.VSAM                11021067
SMR   * DADO QUE NO SE ABRIO                                            11022067
                                                                        11023067
SMR   *     CLOSE BAJARELA.                                             11030067
                                                                        11040057
SMR   *     IF WS-FS-BJRELA IS NOT EQUAL '00'                           11050067
SMR   *        DISPLAY 'ERROR EN CLOSE NOVEDAD = ' WS-FS-BJRELA         11060067
SMR   *        MOVE 9999 TO RETURN-CODE                                 11070067
SMR   *        SET WS-EOF TO TRUE                                       11080067
SMR   *     END-IF.                                                     11090067
                                                                        11100057
                                                                        11110057
            CLOSE LISTADO.                                              11120057
                                                                        11130057
            IF WS-FS-LISTA IS NOT EQUAL '00'                            11140057
               DISPLAY 'ERROR EN CLOSE NOVEDAD = ' WS-FS-LISTA          11150057
               MOVE 9999 TO RETURN-CODE                                 11160057
               SET WS-EOF TO TRUE                                       11170057
            END-IF.                                                     11180057
                                                                        11181067
        9999F-END. EXIT.                                                11190057

