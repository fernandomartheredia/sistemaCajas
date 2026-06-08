       CBL TEST                                                                 
       IDENTIFICATION DIVISION.                                                 
SMR    PROGRAM-ID CSVISDB2.                                             00011000
       AUTHOR SMKRALJEVIC.                                              00011100
                                                                                
      ******************************************************************00012000
      *                                                                *00013000
      *  SISTEMA DE CAJAS DE SEGURIDAD                                 *00014000
      *                                                                *00016000
      *  PROGRAMA DE ALTAS DE VISITAS A CAJAS DE SEGURIDAD             *        
      *  SEGUN ARCHIVO DE NOVEDADES DE VISITAS                         *        
SMR   *  CON SQL EMBEBIDO                                              *00016100
      *                                                                *        
      ******************************************************************00017000
                                                                        00020000
       ENVIRONMENT DIVISION.                                            00020200
       CONFIGURATION SECTION.                                           00020300
       SPECIAL-NAMES.                                                   00020400
           DECIMAL-POINT IS COMMA.                                      00020500
                                                                        00020600
       INPUT-OUTPUT SECTION.                                            00020700
       FILE-CONTROL.                                                    00020800
                                                                                
      * LAYOUT FILE NOVEDAD VISITA                                              
SMR   *    COPY CFSELNOV.                                                       
                                                                                
SMR          SELECT NOVEDAD ASSIGN DDNOV                                        
SMR                 FILE STATUS IS WS-FS-NOV.                                   
                                                                                
SMR   * SE ELIMINA LA SELECT DEL ARCHIVO ALU0054.RELACION.KSDS.VSAM             
SMR   * DADO QUE SE REEMPLAZA PRO LA TABLA DB2 ALU0054.CSALTER                  
                                                                                
SMR   * LAYOUT FILE RELACION CLIENTE/CAJA                                       
SMR   *    COPY CFSELREL.                                                       
                                                                                
SMR   * SE ELIMINA LA SELECT DEL ARCHIVO ALU0054.VISITAS.KSDS.VSAM              
SMR   * DADO QUE SE REEMPLAZA POR LA TABLA DB2 ALU0054.CSATENC                  
                                                                                
SMR   * LAYOUT FILE VISITAS                                                     
SMR   *    SELECT VISITA ASSIGN DDVISIT                                         
SMR   *    ORGANIZATION IS INDEXED                                              
SMR   *    ACCESS MODE IS DYNAMIC                                               
SMR   *    RECORD KEY IS KEY-VISIT                                              
SMR   *    ALTERNATE KEY KEY-VISIT-ALT WITHOUT DUPLICATES                       
SMR   *    FILE STATUS IS WS-FS-VISIT.                                          
                                                                                
      * LAYOUT FILE LISTADO NOVEDADES OK Y NOK                                  
                                                                                
           SELECT LISTADO ASSIGN DDLISTA                                        
               FILE STATUS IS WS-FS-LISTA.                                      
                                                                                
       DATA DIVISION.                                                   00021600
       FILE SECTION.                                                    00021700
                                                                                
       FD NOVEDAD                                                       00021800
           BLOCK CONTAINS 0 RECORDS                                             
           RECORDING MODE IS F.                                                 
                                                                                
       01 REG-NOV-VIS    PIC X(80).                                             
                                                                                
SMR   * SE ELIMINA LA FD DEL ALCHIVO ALU0054.RELACION.KSDS.VSAM DADO QUE        
SMR   * SE REEMPLAZA POR LA TABLA ALU0054.CSALTER                               
                                                                                
SMR   *FD RELACION.                                                             
SMR   *COPY CFDFREL.                                                            
                                                                                
SMR   * SE ELIMINA LA FD DEL ALCHIVO ALU0054.VISITAS.KSDS.VSAM DADO QUE         
SMR   * SE REEMPLAZA POR LA TABLA ALU0054.CSALTER                               
SMR   *FD VISITA.                                                               
SMR   *01 REG-VISIT.                                                            
SMR   *   03 FILLER              PIC X(13).                                     
SMR   *   03 KEY-VISIT.                                                         
SMR   *      05 KEY-NROBOX-VIS   PIC 9(03).                                     
SMR   *      05 KEY-DATE-VIS     PIC 9(08).                                     
SMR   *      05 KEY-HOUR-VIS     PIC 9(06).                                     
SMR   *   03 FILLER              PIC X(50).                                     
                                                                                
       FD LISTADO                                                               
           BLOCK CONTAINS 0 RECORDS                                             
           RECORDING MODE IS F.                                                 
                                                                                
       01 REG-LISTA              PIC X(132).                                    
                                                                                
                                                                                
      ******************************************************************00023000
       WORKING-STORAGE SECTION.                                         00023100
      ******************************************************************00023200
       77 FILLER          PIC X(26) VALUE '* BEGIN WORKING-STORAGE *'.  00023300
       77 FILLER          PIC X(26) VALUE '* CODIGOS RETORNO FILES  *'. 00023500
                                                                                
       77 WS-COUNT-LINE   PIC 99             VALUE 68.                          
       77 WS-COUNT-PAGE   PIC 99             VALUE 01.                          
                                                                                
       77 ERR-EMPTY             PIC X(132)                                      
                VALUE 'ERROR:  REGISTRO DE NOVEDAD VACIO'.                      
       77 ERR-NOTFOUND          PIC X(132)                                      
                VALUE 'ERROR:  RELACION NO ENCONTRADA'.                         
                                                                                
       77 WS-START-SECONDS    PIC 9(05)    VALUE 32400.                         
       77 WS-END-SECONDS      PIC 9(05)    VALUE 63000.                         
                                                                                
       77 WS-START-SEC-VIS    PIC 9(05)    VALUE ZEROS.                         
       77 WS-END-SEC-VIS      PIC 9(05)    VALUE ZEROS.                         
                                                                                
      ********************* FILE STATUS ********************************        
       77 WS-FS-NOV       PIC XX VALUE SPACES.                                  
       77 WS-FS-LISTA     PIC XX VALUE SPACES.                                  
                                                                                
SMR   * NO SE CONTROLA FILE STATUS DE ARCHIVOS REEMPLAZADOS POR TABLAS          
                                                                                
SMR   *77 WS-FS-VISIT     PIC XX VALUE SPACES.                                  
SMR   *77 WS-FS-RELA      PIC XX VALUE SPACES.                                  
                                                                                
SMR   * VARIABLE PARA CONTROLAR SQLCODE                                         
SMR    77  WS-SQLCODE    PIC +++999 USAGE DISPLAY VALUE ZEROS.                  
                                                                                
      ********************** END READ **********************************        
       01  WS-END-READ           PIC X.                                         
           88 WS-EOF                   VALUE 'Y'.                               
           88 WS-NOT-EOF               VALUE 'N'.                               
                                                                                
       01  WS-STATUS-ERROR  PIC X.                                      00024000
           88  WS-SI-ERROR            VALUE 'Y'.                        00024100
           88  WS-NO-ERROR            VALUE 'N'.                        00024200
                                                                                
      **********************  FLAGS        *****************************        
                                                                                
       77 WS-VALID-RECORD               PIC X.                                  
          88 WS-VALID                               VALUE 'Y'.                  
          88 WS-NOT-VALID                           VALUE 'N'.                  
                                                                                
       77 WS-SEARCH-DATA                PIC X.                                  
          88 WS-SEARCH-OK                           VALUE 'Y'.                  
          88 WS-SEARCH-NOK                          VALUE 'N'.                  
                                                                                
       77 WS-SEARCH-RECORD              PIC X.                                  
          88 WS-FOUND                               VALUE 'Y'.                  
          88 WS-NOT-FOUND                           VALUE 'N'.                  
                                                                                
       77 WS-CHANGE                     PIC X.                                  
          88 WS-CHANGED                             VALUE 'Y'.                  
          88 WS-NO-CHANGED                          VALUE 'N'.                  
                                                                                
       77 WS-READING                    PIC X.                                  
          88 WS-READ                                VALUE 'Y'.                  
          88 WS-NOT-READ                            VALUE 'N'.                  
                                                                                
      ********************** ACCEPTED DATE *****************************        
                                                                                
       01 WS-DATE-ACCEPT.                                                       
          03 WS-ACC-YEAR               PIC 9(2).                                
          03 WS-ACC-MONTH              PIC 9(2).                                
          03 WS-ACC-DAY                PIC 9(2).                                
                                                                                
       01 WS-CENTURY.                                                           
          03 WS-CENT               PIC 9(2)       VALUE 20.                     
          03 WS-CENT-YEAR          PIC 9(2).                                    
                                                                                
SMR    01 WS-NROCAJA             PIC S9(3)V  USAGE COMP-3.                      
SMR    01 WS-TIPDOC              PIC X(2).                                      
SMR    01 WS-NRODOC              PIC S9(11)V USAGE COMP-3.                      
SMR    01 WS-AUT-TDOC            PIC X(2).                                      
SMR    01 WS-AUT-NDOC            PIC S9(11)V USAGE COMP-3.                      
SMR    01 WS-BONIF               PIC S9(3)V  USAGE COMP-3.                      
SMR    01 WS-NROCUENTA           PIC S9(5)V  USAGE COMP-3.                      
                                                                                
       01 WS-FILLED-BLANK        PIC X(133)       VALUE ALL ' '.                
                                                                                
      ********************** LAYOUTS FILES  ****************************        
                                                                                
SMR   * COPY TITULO.                                                            
                                                                                
SMR    01 WS-FILLED             PIC X(132) VALUE ALL '*'.                       
                                                                                
SMR    01 WS-TITLE-CENTRAL.                                                     
SMR       03 FILLER             PIC X(02)  VALUE '* '.                          
SMR       03 WS-NAME-PGM        PIC X(12)  VALUE 'PGMXXXXX'.                    
SMR       03 FILLER             PIC X(32)  VALUE SPACES.                        
SMR       03 WS-NAME-LIS        PIC X(50)  VALUE SPACES.                        
SMR       03 FILLER             PIC X(24)  VALUE SPACES.                        
SMR       03 WS-TIT-DATE.                                                       
SMR          05 WS-DAY          PIC 9(02)  VALUE ZEROS.                         
SMR          05 FILLER          PIC X      VALUE '-'.                           
SMR          05 WS-MONTH        PIC 9(02)  VALUE ZEROS.                         
SMR          05 FILLER          PIC X      VALUE '-'.                           
SMR          05 WS-YEAR         PIC 9(04)  VALUE ZEROS.                         
SMR       03 FILLER             PIC X(02)  VALUE ' *'.                          
                                                                                
SMR    01 WS-TITLE-SECOND.                                                      
SMR       03 FILLER             PIC X(118) VALUE '*'.                           
SMR       03 FILLER             PIC X(10)  VALUE 'PAGINA N° '.                  
SMR       03 WS-NRO-PAGE        PIC 9(02)  VALUE ZEROS.                         
SMR       03 FILLER             PIC X(02)  VALUE ' *'.                          
                                                                                
SMR   * SE ELIMINA LA COPY DEL ARCHIVO REEMPLAZADO                              
SMR   * COPY CSRELAC.                                                           
        COPY CSVISIT.                                                           
                                                                                
      *****************************************************************         
      * INCLUDE AREA COMUNICACIONES SQL                                         
      *****************************************************************         
                EXEC SQL                                                        
                                                                                
                  INCLUDE SQLCA                                                 
                                                                                
                END-EXEC.                                                       
                                                                                
      *****************************************************************         
      * INCLUDE TABLA DB2 RELACION                                              
      *****************************************************************         
                EXEC SQL                                                        
                                                                                
                  INCLUDE CSALTER                                               
                                                                                
                END-EXEC.                                                       
                                                                                
      *****************************************************************         
      * INCLUDE TABLA DB2 VISITAS                                               
      *****************************************************************         
                EXEC SQL                                                        
                                                                                
                  INCLUDE CSATENC                                               
                                                                                
                END-EXEC.                                                       
      ********************* LAYOUT LOG NOVEDADES ***********************        
                                                                                
       01 IMP-SUBTITLE.                                                         
          03 FILLER          PIC X(11) VALUE ' ID CAJA ||'.                     
          03 FILLER          PIC X(14) VALUE '   FECHA    ||'.                  
          03 FILLER          PIC X(12) VALUE '    HORA  ||'.                    
          03 FILLER          PIC X(14) VALUE ' HRA.SALIDA ||'.                  
          03 FILLER          PIC X(10) VALUE ' TIPDOC ||'.                      
          03 FILLER          PIC X(15) VALUE '    NRODOC   ||'.                 
          03 FILLER          PIC X(11) VALUE ' TIT-AUT ||'.                     
          03 FILLER          PIC X(10) VALUE ' ESTADO ||'.                      
          03 FILLER          PIC X(34)                                          
                            VALUE '                  DETALLE         '.         
                                                                                
                                                                                
       01 IMP-DETAIL-NOV.                                                       
          03 FILLER              PIC X(03) VALUE SPACES.                        
          03 IMP-IDBOX           PIC 9(03) VALUE ZEROS.                         
          03 SEP01               PIC X(06) VALUE '   || '.                      
          03 IMP-DATE-VIS.                                                      
             05 IMP-VIS-DAY      PIC 9(02) VALUE ZEROS.                         
             05 SEP02            PIC X     VALUE '-'.                           
             05 IMP-VIS-MONTH    PIC 9(02) VALUE ZEROS.                         
             05 SEP03            PIC X     VALUE '-'.                           
             05 IMP-VIS-YEAR     PIC 9(04) VALUE ZEROS.                         
          03 SEP04               PIC X(04) VALUE ' || '.                        
          03 IMP-HOUR.                                                          
             05 IMP-VIS-HOUR     PIC 9(02) VALUE ZEROS.                         
             05 SEP05            PIC X     VALUE ':'.                           
             05 IMP-VIS-MIN      PIC 9(02) VALUE ZEROS.                         
             05 SEP06            PIC X     VALUE ':'.                           
             05 IMP-VIS-SEC      PIC 9(02) VALUE ZEROS.                         
          03 SEP07               PIC X(05) VALUE ' ||  '.                       
          03 IMP-HRDEPART.                                                      
             05 IMP-DEP-HOUR     PIC 9(02) VALUE ZEROS.                         
             05 SEP08            PIC X     VALUE ':'.                           
             05 IMP-DEP-MIN      PIC 9(02) VALUE ZEROS.                         
             05 SEP09            PIC X     VALUE ':'.                           
             05 IMP-DEP-SEC      PIC 9(02) VALUE ZEROS.                         
          03 SEP10               PIC X(07) VALUE '  ||   '.                     
          03 IMP-TIPDOC          PIC X(02) VALUE ZEROS.                         
          03 SEP11               PIC X(06) VALUE '   || '.                      
          03 IMP-NRODOC          PIC 9(11) VALUE ZEROS.                         
          03 SEP12               PIC X(06) VALUE ' ||   '.                      
          03 IMP-TITAUT          PIC X     VALUE SPACES.                        
          03 SEP13               PIC X(09) VALUE '     ||  '.                   
          03 IMP-STATE           PIC X(03) VALUE SPACES.                        
          03 SEP14               PIC X(06) VALUE '   || '.                      
          03 IMP-DET-NOV         PIC X(33) VALUE SPACES.                        
                                                                                
                                                                                
       01 IMP-ERROR-LINE.                                                       
          03 FILLER         PIC X(06) VALUE 'ERROR:'.                           
          03 FILLER         PIC X(02) VALUE SPACES.                             
          03 ERR1           PIC XX    VALUE SPACES.                             
          03 FILLER         PIC X(03) VALUE SPACES.                             
          03 ERR2           PIC X(25) VALUE SPACES.                             
          03 ERR3           PIC X(21) VALUE SPACES.                             
          03 FILLER         PIC X(05) VALUE SPACES.                             
          03 ERR4           PIC XX    VALUE SPACES.                             
          03 FILLER         PIC X(04) VALUE SPACES.                             
          03 ERR5           PIC X(25) VALUE SPACES.                             
          03 FILLER         PIC X(07) VALUE SPACES.                             
          03 ERR6           PIC XX    VALUE SPACES.                             
          03 FILLER         PIC X(10) VALUE SPACES.                             
          03 ERR7           PIC XX    VALUE SPACES.                             
                                                                                
       01 IMP-RIGHT-LINE.                                                       
          03 FILLER         PIC X(132)                                          
                      VALUE 'REGISTRO DE NOVEDAD VALIDADO'.                     
                                                                                
                                                                                
      **********************  DATE & HOUR  *****************************        
       01 WS-DATE-VIS.                                                          
          03 WS-DATE-VIS-YEAR    PIC 9999           VALUE ZEROS.                
          03 WS-DATE-VIS-MONTH   PIC 99             VALUE ZEROS.                
          03 WS-DATE-VIS-DAY     PIC 99             VALUE ZEROS.                
                                                                                
       01 WS-DATE-DB.                                                           
          03 WS-DATE-DB-YEAR    PIC 9999           VALUE ZEROS.                 
          03 FILLER              PIC X              VALUE '-'.                  
          03 WS-DATE-DB-MONTH   PIC 99             VALUE ZEROS.                 
          03 FILLER              PIC X              VALUE '-'.                  
          03 WS-DATE-DB-DAY     PIC 99             VALUE ZEROS.                 
                                                                                
       01 WS-DATE-COMP.                                                         
          03 WS-DATE-COMP-DAY    PIC 99             VALUE ZEROS.                
          03 FILLER              PIC X              VALUE '-'.                  
          03 WS-DATE-COMP-MONTH  PIC 99             VALUE ZEROS.                
          03 FILLER              PIC X              VALUE '-'.                  
          03 WS-DATE-COMP-YEAR   PIC 9999           VALUE ZEROS.                
                                                                                
       01 WS-HOUR-VIS.                                                          
          03 WS-VIS-HOUR         PIC 99             VALUE ZEROS.                
          03 WS-VIS-MIN          PIC 99             VALUE ZEROS.                
          03 WS-VIS-SEC          PIC 99             VALUE ZEROS.                
                                                                                
       01 WS-HOUR-DB.                                                           
          03 WS-DB-HOUR         PIC 99             VALUE ZEROS.                 
          03 FILLER             PIC X              VALUE ':'.                   
          03 WS-DB-MIN          PIC 99             VALUE ZEROS.                 
          03 FILLER             PIC X              VALUE ':'.                   
          03 WS-DB-SEC          PIC 99             VALUE ZEROS.                 
                                                                                
       01 WS-HOUR-DB2.                                                          
          03 WS-DB2-HOUR         PIC 99             VALUE ZEROS.                
          03 FILLER             PIC X              VALUE ':'.                   
          03 WS-DB2-MIN          PIC 99             VALUE ZEROS.                
          03 FILLER             PIC X              VALUE ':'.                   
          03 WS-DB2-SEC          PIC 99             VALUE ZEROS.                
       01 WS-HOUR-COMP.                                                         
          03 WS-COMP-HOUR         PIC 99             VALUE ZEROS.               
          03 WS-COMP-MIN          PIC 99             VALUE ZEROS.               
          03 WS-COMP-SEC          PIC 99             VALUE ZEROS.               
                                                                                
       01 IMP-DATE.                                                             
          03 IMP-DATE-YEAR       PIC 9999           VALUE ZEROS.                
          03 IMP-DATE-MONTH      PIC 99             VALUE ZEROS.                
          03 IMP-DATE-DAY        PIC 99             VALUE ZEROS.                
                                                                                
       01  WS-PGMRUFEC              PIC X(8)     VALUE 'PGMRUFEC'.              
                                                                                
      ********************** PGMRUFEC ***********************************       
       01  WS-CURR-DATE.                                                        
           02 WS-CURR-YEAR          PIC 9(4).                                   
           02 WS-CURR-MONTH         PIC 9(2).                                   
           02 WS-CURR-DAY           PIC 9(2).                                   
      ******************************************************************        
       01 LK-AREA.                                                              
          03 LK-DATE.                                                           
             05 LK-YEAR   PIC 9999.                                             
             05 LK-MONTH  PIC 99.                                               
             05 LK-DAY    PIC 99.                                               
          03 FILLER       PIC X(22).                                            
                                                                                
                                                                                
      ******************************************************************        
       PROCEDURE DIVISION.                                              00054900
      ******************************************************************        
                                                                                
      ******************************************************************00055000
      *  CUERPO PRINCIPAL DEL PROGRAMA                                 *00055200
      ******************************************************************00057000
       MAIN-PROGRAM-BEGIN.                                              00060000
                                                                        00060100
           PERFORM 1000I-BEGIN THRU                                     00060200
                   1000F-BEGIN.                                         00060300
                                                                        00060400
           PERFORM 2000I-PROCESS THRU                                   00060500
                   2000F-PROCESS UNTIL WS-EOF.                          00060600
                                                                        00060800
           PERFORM 9999I-END THRU                                       00061200
                   9999F-END.                                           00061300
                                                                        00061400
       MAIN-PROGRAM-FINAL.                                              00061500
           EXIT.                                                        00061600
                                                                        00061700
           GOBACK.                                                      00061800
                                                                                
                                                                                
      ********************** INICIO **********************************  *       
                                                                                
       1000I-BEGIN.                                                     00061900
                                                                                
           SET WS-NOT-READ TO TRUE.                                             
                                                                                
           ACCEPT WS-DATE-ACCEPT FROM DATE.                                     
                                                                                
           MOVE WS-ACC-YEAR    TO WS-CENT-YEAR.                                 
           MOVE WS-ACC-DAY     TO WS-DAY.                                       
           MOVE WS-ACC-MONTH   TO WS-MONTH.                                     
           MOVE WS-CENTURY     TO WS-YEAR.                                      
                                                                                
           SET WS-NOT-EOF TO TRUE.                                              
                                                                                
                                                                                
      ******************    OPEN FILES      *****************************       
                                                                                
           OPEN INPUT NOVEDAD.                                                  
                                                                                
           IF WS-FS-NOV IS NOT EQUAL '00'                                       
                                                                                
              DISPLAY 'ERROR EN OPEN NOVEDAD = ' WS-FS-NOV                      
              MOVE 9999 TO RETURN-CODE                                          
              SET WS-EOF TO TRUE                                                
                                                                                
           END-IF.                                                              
                                                                                
SMR   * NO SE ABRE EL ARCHIVO ALU0054.RELACION.KSDS.VSAM                        
SMR   * DADO QUE SE REEMPLAZA POR TABLAA ALU0054.CSALTER                        
                                                                                
SMR   *    OPEN I-O RELACION.                                                   
                                                                                
SMR   *    IF WS-FS-RELA IS NOT EQUAL '00'                                      
SMR   *       DISPLAY 'ERROR EN OPEN NOVEDAD = ' WS-FS-RELA                     
SMR   *       MOVE 9999 TO RETURN-CODE                                          
SMR   *       SET WS-EOF TO TRUE                                                
                                                                                
SMR   *    END-IF.                                                              
                                                                                
                                                                                
           OPEN OUTPUT  LISTADO.                                                
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL '00'                                     
              DISPLAY 'ERROR EN OPEN LISTADO = ' WS-FS-LISTA                    
              MOVE 9999 TO RETURN-CODE                                          
              SET WS-EOF TO TRUE                                                
                                                                                
           END-IF.                                                              
                                                                                
SMR   * NO SE ABRE EL ARCHIVO ALU0054.VISITAS.KSDS.VSAM DADO QUE                
SMR   * SE REEMPLAZA POR LA TABLA ALU0054.CSATENC                               
                                                                                
SMR   *    OPEN I-O VISITA.                                                     
                                                                                
SMR   *    IF WS-FS-VISIT IS NOT EQUAL '00'                                     
SMR   *       DISPLAY 'ERROR EN OPEN VISITA = ' WS-FS-VISIT                     
SMR   *       MOVE 9999 TO RETURN-CODE                                          
SMR   *       SET WS-EOF TO TRUE                                                
                                                                                
SMR   *    END-IF.                                                              
                                                                                
           MOVE 'LISTADO DE NOVEDADES DE VISITAS A CAJAS DE SEGURIDAD'          
                           TO WS-NAME-LIS.                                      
SMR        MOVE 'CSVISDB2' TO WS-NAME-PGM.                                      
                                                                                
                                                                                
           PERFORM 6500I-PRINT-TITLE THRU                                       
                   6500F-PRINT-TITLE.                                           
                                                                                
       1000F-BEGIN. EXIT.                                                       
                                                                                
                                                                                
      ***********************  PROCESS      *****************************       
                                                                                
       2000I-PROCESS.                                                           
                                                                                
           SET WS-VALID TO TRUE                                                 
           SET WS-SEARCH-OK TO TRUE                                             
           SET WS-NO-CHANGED TO TRUE                                            
                                                                                
           READ NOVEDAD INTO REG-CAJA-VIS.                                      
                                                                                
           MOVE VI-TIP-DOC-VIS TO WS-TIPDOC                                     
           MOVE VI-NRO-DOC-VIS TO WS-NRODOC                                     
           MOVE VI-NRO-CAJA-VIS TO WS-NROCAJA                                   
                                                                                
           EVALUATE WS-FS-NOV                                                   
           WHEN '00'                                                    00078300
                                                                                
                SET WS-READ TO TRUE                                             
                DISPLAY 'CERO CERO'                                             
                PERFORM 6200I-MOVE-DETAIL                                       
                   THRU 6200F-MOVE-DETAIL                                       
                                                                                
                PERFORM 6250I-PRINT-DETAIL                                      
                   THRU 6250F-PRINT-DETAIL                                      
                                                                                
                PERFORM 2100I-VALIDATE-NOV                                      
                   THRU 2100F-VALIDATE-NOV                                      
                                                                                
                                                                        00078400
                                                                                
                                                                        00078800
           WHEN '10'                                                    00078900
                                                                                
                IF WS-NOT-READ                                                  
                   PERFORM 6450I-ERROR-EMPTY  THRU                              
                           6450F-ERROR-EMPTY                                    
                END-IF                                                          
                SET WS-EOF TO TRUE                                      00079000
           WHEN OTHER                                                           
                DISPLAY '* ERROR EN LECTURA NOVEDAD = ' WS-FS-NOV       00079400
                                                                                
           END-EVALUATE.                                                00079500
                                                                                
       2000F-PROCESS. EXIT.                                                     
                                                                                
                                                                                
      ******************************************************************        
      *   VALIDACION DE CAMPOS DE REGISTROS DE NOVEDAD                 *        
      ******************************************************************        
                                                                                
       2100I-VALIDATE-NOV.                                                      
                                                                                
           SET WS-NO-ERROR TO TRUE.                                             
                                                                                
      ******************************************************************        
      * VALIDACION DE CONSISTENCIA E INTEGRIDAD DE DATOS               *        
      ******************************************************************        
                                                                                
      ********************  VALIDA IDCAJA     **************************        
                                                                                
           IF VI-NRO-CAJA-VIS IS EQUAL SPACES OR LOW-VALUES                     
                                                                                
              MOVE SPACES TO IMP-DETAIL-NOV                                     
              MOVE '   || '    TO  SEP14                                        
                                                                                
              MOVE ' IDCAJA VACIO ' TO IMP-DET-NOV                              
              SET WS-NOT-VALID TO TRUE                                          
              DISPLAY 'WRONG 1'                                                 
              PERFORM 6000I-WRITE-WRONG THRU                                    
                      6000F-WRITE-WRONG                                         
                                                                                
           ELSE                                                                 
                                                                                
               IF VI-NRO-CAJA-VIS > 0  AND VI-NRO-CAJA-VIS < 352                
                                                                                
                  CONTINUE                                                      
                                                                                
               ELSE                                                             
                                                                                
                  SET  WS-NOT-VALID TO TRUE                                     
                                                                                
                  MOVE SPACES TO IMP-DETAIL-NOV                                 
                   MOVE '   || '    TO  SEP14                                   
                  MOVE ' IDCAJA FUERA DE RANGO ' TO IMP-DET-NOV                 
                  DISPLAY 'WRONG 2'                                             
                  PERFORM 6000I-WRITE-WRONG THRU                                
                      6000F-WRITE-WRONG                                         
                                                                                
               END-IF                                                           
                                                                                
           END-IF.                                                              
                                                                                
                                                                                
      ********************  VALIDA TIT-AUT    **************************        
                                                                                
           IF VI-TIT-AUT IS EQUAL TO SPACES OR LOW-VALUES                       
                                                                                
                  MOVE SPACES TO IMP-DETAIL-NOV                                 
                   MOVE '   || '    TO  SEP14                                   
                  MOVE ' TIT-AUT VACIO ' TO  IMP-DET-NOV                        
                  SET WS-NOT-VALID TO TRUE                                      
                  DISPLAY 'WRONG 3'                                             
                  PERFORM 6000I-WRITE-WRONG THRU                                
                          6000F-WRITE-WRONG                                     
                                                                                
           ELSE                                                                 
                                                                                
                  IF VI-TIT-AUT IS EQUAL TO 'T' OR                              
                     VI-TIT-AUT IS EQUAL TO 'A'                                 
                                                                                
                        CONTINUE                                                
                                                                                
                  ELSE                                                          
                                                                                
                       MOVE SPACES TO IMP-DETAIL-NOV                            
                        MOVE '   || '    TO  SEP14                              
                       MOVE ' TIT-AUT INVALIDO ' TO  IMP-DET-NOV                
                       SET WS-NOT-VALID TO TRUE                                 
                        DISPLAY 'WRONG 4'                                       
                       PERFORM 6000I-WRITE-WRONG THRU                           
                               6000F-WRITE-WRONG                                
                                                                                
                  END-IF                                                        
                                                                                
           END-IF.                                                              
                                                                                
                                                                                
      *********************  VALIDA FECHA      *************************        
                                                                                
           IF VI-FECHA-VIS IS EQUAL ZEROS OR LOW-VALUES                         
                                                                                
                  MOVE SPACES TO IMP-DETAIL-NOV                                 
                   MOVE '   || '    TO  SEP14                                   
                  MOVE ' FECHA VACIA ' TO  IMP-DET-NOV                          
                  SET WS-NOT-VALID TO TRUE                                      
                 DISPLAY 'WRONG 5'                                              
                  PERFORM 6000I-WRITE-WRONG THRU                                
                          6000F-WRITE-WRONG                                     
                                                                                
           ELSE                                                                 
                                                                                
                  PERFORM 7000I-CURR-DATE THRU                                  
                          7000F-CURR-DATE                                       
                                                                                
                  IF RETURN-CODE IS EQUAL TO 05                                 
                                                                                
                       SET WS-NOT-VALID TO TRUE                                 
                                                                                
                       MOVE SPACES TO IMP-DETAIL-NOV                            
                        MOVE '   || '    TO  SEP14                              
                       MOVE ' FECHA INVALIDA ' TO  IMP-DET-NOV                  
                       DISPLAY 'WRONG 6'                                        
                       PERFORM 6000I-WRITE-WRONG THRU                           
                               6000F-WRITE-WRONG                                
                                                                                
                  END-IF                                                        
                                                                                
           END-IF.                                                              
                                                                                
                                                                                
      ********************  VALIDA HORA     **************************          
                                                                                
           IF VI-HORA-VIS IS EQUAL ZEROS OR LOW-VALUES                          
                                                                                
                  MOVE SPACES TO IMP-DETAIL-NOV                                 
                   MOVE '   || '    TO  SEP14                                   
                  MOVE ' HORA INGRESO VACIA ' TO  IMP-DET-NOV                   
                  SET WS-NOT-VALID TO TRUE                                      
                  DISPLAY 'WRONG 7'                                             
                  PERFORM 6000I-WRITE-WRONG THRU                                
                          6000F-WRITE-WRONG                                     
                                                                                
           ELSE                                                                 
                                                                                
                  MOVE VI-HORA-VIS TO WS-HOUR-VIS                               
                                                                                
                  COMPUTE WS-START-SEC-VIS =                                    
                          (WS-VIS-HOUR * 3600) +                                
                          (WS-VIS-MIN  * 60  ) +                                
                          (WS-VIS-SEC        )                                  
                                                                                
                  IF WS-START-SEC-VIS IS >= WS-START-SECONDS AND                
                     WS-START-SEC-VIS IS <= WS-END-SECONDS                      
                                                                                
                          CONTINUE                                              
                                                                                
                  ELSE                                                          
                                                                                
                           MOVE SPACES TO IMP-DETAIL-NOV                        
                            MOVE '   || '    TO  SEP14                          
                           MOVE ' HORA INGRESO FUERA DE RANGO'                  
                                TO  IMP-DET-NOV                                 
                           SET WS-NOT-VALID TO TRUE                             
                           DISPLAY 'WRONG 8'                                    
                           PERFORM 6000I-WRITE-WRONG THRU                       
                                   6000F-WRITE-WRONG                            
                                                                                
                  END-IF                                                        
                                                                                
           END-IF.                                                              
                                                                                
                                                                                
      *******************  VALIDA HRA SALIDA  **************************        
                                                                                
           IF VI-HORA-SALIDA IS EQUAL ZEROS OR LOW-VALUES                       
      *       VI-HORA-SALIDA IS EQUAL LOW-VALUES                                
                                                                                
                  MOVE SPACES TO IMP-DETAIL-NOV                                 
                   MOVE '   || '    TO  SEP14                                   
                  MOVE ' HORA EGRESO VACIA ' TO  IMP-DET-NOV                    
                  SET WS-NOT-VALID TO TRUE                                      
                  DISPLAY 'WRONG 9'                                             
                  PERFORM 6000I-WRITE-WRONG THRU                                
                          6000F-WRITE-WRONG                                     
                                                                                
           ELSE                                                                 
                                                                                
                  MOVE VI-HORA-SALIDA TO WS-HOUR-VIS                            
                                                                                
                  COMPUTE WS-END-SEC-VIS =                                      
                          (WS-VIS-HOUR * 3600) +                                
                          (WS-VIS-MIN  * 60  ) +                                
                          (WS-VIS-SEC        )                                  
                                                                                
                  IF WS-END-SEC-VIS IS >= WS-START-SECONDS AND                  
                     WS-END-SEC-VIS IS <= WS-END-SECONDS                        
                                                                                
                          CONTINUE                                              
                                                                                
                  ELSE                                                          
                                                                                
                           MOVE SPACES TO IMP-DETAIL-NOV                        
                            MOVE '   || '    TO  SEP14                          
                           MOVE ' HORA EGRESO FUERA DE RANGO'                   
                                TO  IMP-DET-NOV                                 
                           SET WS-NOT-VALID TO TRUE                             
                           DISPLAY 'WRONG 10'                                   
                           PERFORM 6000I-WRITE-WRONG THRU                       
                                   6000F-WRITE-WRONG                            
                                                                                
                  END-IF                                                        
                                                                                
            END-IF.                                                             
                                                                                
                                                                                
      ********************  VALIDA TIPDOC     **************************        
                                                                                
           IF VI-TIP-DOC-VIS IS EQUAL ZEROS OR LOW-VALUES                       
                                                                                
                  MOVE SPACES TO IMP-DETAIL-NOV                                 
                   MOVE '   || '    TO  SEP14                                   
                  MOVE ' TIPDOC VACIO ' TO  IMP-DET-NOV                         
                  SET WS-NOT-VALID TO TRUE                                      
                  SET WS-SEARCH-NOK TO TRUE                                     
                  DISPLAY 'WRONG 11'                                            
                  PERFORM 6000I-WRITE-WRONG THRU                                
                          6000F-WRITE-WRONG                                     
                                                                                
           ELSE                                                                 
                                                                                
              IF VI-TIP-DOC-VIS IS NOT EQUAL TO ('DU' AND 'PA' AND 'PE')        
                                                                                
                    MOVE SPACES TO IMP-DETAIL-NOV                               
                     MOVE '   || '    TO  SEP14                                 
                    MOVE ' TIPDOC INVALIDO' TO  IMP-DET-NOV                     
                    SET WS-NOT-VALID TO TRUE                                    
                    SET WS-SEARCH-NOK TO TRUE                                   
                    DISPLAY 'WRONG 11'                                          
                    PERFORM 6000I-WRITE-WRONG THRU                              
                            6000F-WRITE-WRONG                                   
                                                                                
                 ELSE                                                           
                                                                                
                    CONTINUE                                                    
                                                                                
                 END-IF                                                         
                                                                                
           END-IF.                                                              
                                                                                
                                                                                
      ********************  VALIDA NRODOC     **************************        
                                                                                
           IF VI-NRO-DOC-VIS IS EQUAL ZEROS OR LOW-VALUES                       
                                                                                
                  MOVE SPACES TO IMP-DETAIL-NOV                                 
                   MOVE '   || '    TO  SEP14                                   
                  MOVE ' NRODOC VACIO ' TO  IMP-DET-NOV                         
                  SET WS-NOT-VALID TO TRUE                                      
                  SET WS-SEARCH-NOK TO TRUE                                     
                  DISPLAY 'WRONG 12'                                            
                  PERFORM 6000I-WRITE-WRONG THRU                                
                          6000F-WRITE-WRONG                                     
                                                                                
           ELSE                                                                 
                                                                                
                  IF (VI-NRO-DOC-VIS IS NOT NUMERIC) OR                         
                     (VI-NRO-DOC-VIS < 0)                                       
                                                                                
                     MOVE SPACES TO IMP-DETAIL-NOV                              
                      MOVE '   || '    TO  SEP14                                
                     MOVE ' NRODOC INVALIDO ' TO IMP-DET-NOV                    
                     SET WS-NOT-VALID TO TRUE                                   
                     SET WS-SEARCH-NOK TO TRUE                                  
                      DISPLAY 'WRONG 13'                                        
                     PERFORM 6000I-WRITE-WRONG THRU                             
                             6000F-WRITE-WRONG                                  
                                                                                
                  ELSE                                                          
                                                                                
                     CONTINUE                                                   
                                                                                
                  END-IF                                                        
                                                                                
           END-IF.                                                              
                                                                                
                                                                                
      **************** SI NOVEDAD VALIDADA     ************************         
                                                                                
           IF WS-VALID                                                          
                                                                                
                                                                                
              IF VI-TIT-AUT IS EQUAL 'T'                                        
                                                                                
SMR   * NO SE ACCEDE EN FORMA INDEXADA AL ARCHIVO                               
SMR   * ALU0054.RELACION.KSDS.VSAM SINO A LA TABLA ALU0054.CSALTER              
                                                                                
SMR   *           MOVE VI-TIP-DOC-VIS  TO  KEY-REL-TIPDOC                       
SMR   *           MOVE VI-NRO-DOC-VIS  TO  KEY-REL-NRODOC                       
SMR   *           MOVE VI-NRO-CAJA-VIS TO  KEY-REL-NROBOX                       
                                                                                
                  PERFORM 4700I-READ-REL THRU                                   
                          4700F-READ-REL                                        
                                                                                
              ELSE                                                              
                                                                                
                 IF VI-TIT-AUT IS EQUAL 'A'                                     
                                                                                
SMR   *             MOVE VI-NRO-CAJA-VIS TO KEY-REL-NROBOX                      
SMR   *             DISPLAY KEY-REL-NROBOX                                      
SMR   *             DISPLAY VI-NRO-DOC-VIS                                      
                                                                                
                    PERFORM 4800I-READ-RELA THRU                                
                            4800F-READ-RELA                                     
                                                                                
                 END-IF                                                         
              END-IF                                                            
                                                                                
                                                                                
                                                                                
              IF WS-FOUND                                                       
                                                                                
      *           PERFORM 4600I-READ-LISTADO THRU                               
      *                   4600F-READ-LISTADO                                    
                                                                                
                                                                                
      *            REWRITE REG-LISTA FROM IMP-DETAIL-NOV                        
                                                                                
                   MOVE 'OK' TO IMP-STATE                                       
                   MOVE ' DATOS CONSISTENTES ' TO IMP-DET-NOV                   
                  PERFORM 7200I-WRITE-MASTER THRU                               
                          7200F-WRITE-MASTER                                    
                                                                                
              ELSE                                                              
                                                                                
      *           PERFORM 6300I-WRITE-NOTFOUND THRU                             
      *                   6300F-WRITE-NOTFOUND                                  
                  MOVE SPACES TO IMP-DETAIL-NOV                                 
                  MOVE '     ||  ' TO  SEP13                                    
                  MOVE '   || '    TO  SEP14                                    
                  MOVE 'NOK' TO IMP-STATE                                       
                  MOVE ' RELACION NO ENCONTRADA ' TO IMP-DET-NOV                
                  PERFORM 6000I-WRITE-WRONG THRU                                
                         6000F-WRITE-WRONG                                      
                  MOVE SPACES TO IMP-STATE IMP-DET-NOV                          
                 PERFORM 6600I-MOVE-SEP THRU                                    
                         6600F-MOVE-SEP                                         
              END-IF                                                            
                                                                                
                                                                                
           ELSE                                                                 
                MOVE '     ||  ' TO  SEP13                                      
                MOVE '   || '    TO  SEP14                                      
                MOVE 'NOK' TO IMP-STATE                                         
                MOVE ' NOV. VISITA NO VALIDADA ' TO IMP-DET-NOV                 
                 PERFORM 6000I-WRITE-WRONG THRU                                 
                         6000F-WRITE-WRONG                                      
                 PERFORM 6600I-MOVE-SEP THRU                                    
                         6600F-MOVE-SEP                                         
                MOVE SPACES TO IMP-STATE                                        
                               IMP-DET-NOV                                      
      *           PERFORM 4600I-READ-LISTADO THRU                               
      *                   4600F-READ-LISTADO                                    
                                                                                
                                                                                
      *           REWRITE REG-LISTA FROM IMP-DETAIL-NOV                         
             END-IF.                                                            
                                                                                
       2100F-VALIDATE-NOV. EXIT.                                                
                                                                                
                                                                                
       4600I-READ-LISTADO.                                                      
                                                                                
           MOVE VI-FECHA-VIS        TO WS-DATE-VIS                              
           MOVE WS-DATE-VIS-YEAR    TO WS-DATE-COMP-YEAR                        
           MOVE WS-DATE-VIS-MONTH   TO WS-DATE-COMP-MONTH                       
           MOVE WS-DATE-VIS-DAY     TO WS-DATE-COMP-MONTH                       
                                                                                
           MOVE VI-HORA-VIS         TO WS-HOUR-VIS.                             
           MOVE WS-VIS-HOUR         TO WS-COMP-HOUR                             
           MOVE WS-VIS-MIN          TO WS-COMP-MIN                              
           MOVE WS-VIS-SEC          TO WS-COMP-SEC                              
                                                                                
      *    READ LISTADO INTO IMP-DETAIL-NOV                                     
                                                                                
           EVALUATE WS-FS-LISTA                                                 
                                                                                
               WHEN 00                                                          
                                                                                
                  IF WS-DATE-COMP IS EQUAL TO IMP-DATE-VIS AND                  
                     WS-HOUR-COMP IS EQUAL TO IMP-HOUR                          
                                                                                
                     CONTINUE                                                   
                                                                                
                  END-IF                                                        
                                                                                
               WHEN 23                                                          
                                                                                
                  DISPLAY 'REGISTRO NO ENCONTRADO'                              
                                                                                
               WHEN OTHER                                                       
                                                                                
                   DISPLAY "* ERROR EN READ LISTADO = " WS-FS-LISTA             
                   MOVE 9999 TO RETURN-CODE                                     
                   SET WS-EOF TO TRUE                                           
                                                                                
           END-EVALUATE.                                                        
                                                                                
       4600F-READ-LISTADO. EXIT.                                                
                                                                                
                                                                                
       4700I-READ-REL.                                                          
                                                                                
      * NO SE LEE EL ARCHIVO ALU0054.KSDS.VSAM SINO LA TABLA ALU0054.CSA        
      * LA TABLA ALU0054.CSALTER                                                
                                                                                
SMR   *    READ RELACION INTO CR-RELA.                                          
                                                                                
SMR   *    EVALUATE WS-FS-RELA                                                  
                                                                                
SMR   *        WHEN 00                                                          
SMR   *              SET WS-FOUND TO TRUE                                       
                                                                                
SMR   *        WHEN 23                                                          
SMR   *              SET WS-NOT-FOUND TO TRUE                                   
SMR   *        WHEN OTHER                                                       
SMR   *           DISPLAY "* ERROR EN READ RELAC = " WS-FS-RELA                 
SMR   *         MOVE 9999 TO RETURN-CODE                                        
SMR   *          SET WS-EOF TO TRUE                                             
                                                                                
SMR   *    END-EVALUATE.                                                        
                                                                                
           EXEC SQL                                                             
             SELECT CS_TIP_DOC,                                                 
                    CS_NRO_DOC,                                                 
                    CS_NRO_CAJA,                                                
                    CS_TIP_CUENTA,                                              
                    CS_NRO_CUENTA,                                              
                    CS_TIP_DOC_AUT,                                             
                    CS_NRO_DOC_AUT,                                             
                    CS_POR_BONIF_COMI,                                          
                    CS_FEC_ALTA                                                 
                                                                                
             INTO :AL-CS-TIP-DOC,                                               
                  :AL-CS-NRO-DOC,                                               
                  :AL-CS-NRO-CAJA,                                              
                  :AL-CS-TIP-CUENTA,                                            
                  :AL-CS-NRO-CUENTA,                                            
                  :AL-CS-TIP-DOC-AUT,                                           
                  :AL-CS-NRO-DOC-AUT,                                           
                  :AL-CS-POR-BONIF-COMI,                                        
                  :AL-CS-FEC-ALTA                                               
                                                                                
             FROM ALU0054.CSALTER                                               
             WHERE CS_TIP_DOC   = :WS-TIPDOC AND                                
                   CS_NRO_DOC   = :WS-NRODOC AND                                
                   CS_NRO_CAJA  = :WS-NROCAJA                                   
                                                                                
           END-EXEC.                                                            
                                                                                
           MOVE SQLCODE  TO WS-SQLCODE                                          
                                                                                
           EVALUATE TRUE                                                        
                                                                                
           WHEN SQLCODE EQUAL ZEROS                                             
                                                                                
                   SET WS-FOUND TO TRUE                                         
                                                                                
           WHEN SQLCODE EQUAL +100                                              
                                                                                
                SET WS-NOT-FOUND TO TRUE                                        
                                                                                
                DISPLAY 'RELACION NO ENCONTRADA '                               
                                                                                
           WHEN OTHER                                                           
                                                                                
                 MOVE SQLCODE  TO WS-SQLCODE                                    
                 DISPLAY 'ERROR SEARCH RELACION         = ' WS-SQLCODE          
                 SET WS-EOF TO TRUE                                             
                                                                                
            END-EVALUATE.                                                       
       4700F-READ-REL. EXIT.                                                    
                                                                                
                                                                                
       4800I-READ-RELA.                                                         
                                                                                
SMR   *    READ RELACION INTO AL-RELA                                           
SMR   *         KEY IS KEY-REL-NROBOX.                                          
SMR   *    DISPLAY AL-AUT-NDOC                                                  
SMR   *    EVALUATE WS-FS-RELA                                                  
                                                                                
SMR   *       WHEN 00                                                           
                                                                                
SMR   *           IF VI-TIP-DOC-VIS IS EQUAL TO AL-AUT-TDOC AND                 
SMR   *              VI-NRO-DOC-VIS IS EQUAL TO AL-AUT-NDOC                     
                                                                                
SMR   *              SET WS-FOUND TO TRUE                                       
                                                                                
SMR   *           ELSE                                                          
                                                                                
SMR   *              SET WS-NOT-FOUND TO TRUE                                   
                                                                                
SMR   *          END-IF                                                         
                                                                                
SMR   *        WHEN 23                                                          
SMR   *              SET WS-NOT-FOUND TO TRUE                                   
SMR   *        WHEN OTHER                                                       
SMR   *           DISPLAY "* ERROR EN READ RELAC = " WS-FS-RELA                 
SMR   *         MOVE 9999 TO RETURN-CODE                                        
SMR   *          SET WS-EOF TO TRUE                                             
                                                                                
SMR   *    END-EVALUATE.                                                        
                                                                                
SMR        EXEC SQL                                                             
SMR          SELECT CS_TIP_DOC,                                                 
SMR                 CS_NRO_DOC,                                                 
SMR                 CS_NRO_CAJA,                                                
SMR                 CS_TIP_CUENTA,                                              
SMR                 CS_NRO_CUENTA,                                              
SMR                 CS_TIP_DOC_AUT,                                             
SMR                 CS_NRO_DOC_AUT,                                             
SMR                 CS_POR_BONIF_COMI,                                          
SMR                 CS_FEC_ALTA                                                 
                                                                                
SMR          INTO :AL-CS-TIP-DOC,                                               
SMR               :AL-CS-NRO-DOC,                                               
SMR               :AL-CS-NRO-CAJA,                                              
SMR               :AL-CS-TIP-CUENTA,                                            
SMR               :AL-CS-NRO-CUENTA,                                            
SMR               :AL-CS-TIP-DOC-AUT,                                           
SMR               :AL-CS-NRO-DOC-AUT,                                           
SMR               :AL-CS-POR-BONIF-COMI,                                        
SMR               :AL-CS-FEC-ALTA                                               
                                                                                
SMR          FROM ALU0054.CSALTER                                               
SMR          WHERE  CS_NRO_CAJA  = :WS-NROCAJA                                  
                                                                                
SMR        END-EXEC.                                                            
                                                                                
SMR        MOVE SQLCODE  TO WS-SQLCODE                                          
                                                                                
SMR        EVALUATE TRUE                                                        
                                                                                
SMR        WHEN SQLCODE EQUAL ZEROS                                             
                                                                                
SMR               IF VI-TIP-DOC-VIS IS EQUAL TO AL-CS-TIP-DOC-AUT AND           
SMR                  VI-NRO-DOC-VIS IS EQUAL TO AL-CS-NRO-DOC-AUT               
                                                                                
SMR                  SET WS-FOUND TO TRUE                                       
                                                                                
SMR               ELSE                                                          
                                                                                
SMR                  SET WS-NOT-FOUND TO TRUE                                   
                                                                                
SMR               END-IF                                                        
                                                                                
SMR        WHEN SQLCODE EQUAL +100                                              
                                                                                
SMR             SET WS-NOT-FOUND TO TRUE                                        
                                                                                
SMR             DISPLAY 'RELACION NO ENCONTRADA '                               
                                                                                
SMR        WHEN OTHER                                                           
                                                                                
SMR              MOVE SQLCODE  TO WS-SQLCODE                                    
SMR              DISPLAY 'ERROR SEARCH RELACION         = ' WS-SQLCODE          
SR               SET WS-EOF TO TRUE                                             
                                                                                
SMR         END-EVALUATE.                                                       
                                                                                
       4800F-READ-RELA. EXIT.                                                   
                                                                                
                                                                                
       6000I-WRITE-WRONG.                                                       
                                                                                
           WRITE REG-LISTA FROM IMP-DETAIL-NOV AFTER 1                          
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                                  
                DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LISTA              
                SET WS-EOF TO TRUE                                              
           END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-LINE.                                              
                                                                                
       6000F-WRITE-WRONG. EXIT.                                                 
                                                                                
                                                                                
       6200I-MOVE-DETAIL.                                                       
                                                                                
           MOVE VI-TIP-DOC-VIS      TO IMP-TIPDOC                               
           MOVE VI-NRO-DOC-VIS      TO IMP-NRODOC                               
           MOVE VI-NRO-CAJA-VIS     TO IMP-IDBOX                                
           MOVE VI-FECHA-VIS        TO WS-DATE-VIS                              
           MOVE WS-DATE-VIS-YEAR    TO IMP-VIS-YEAR                             
           MOVE WS-DATE-VIS-MONTH   TO IMP-VIS-MONTH                            
           MOVE WS-DATE-VIS-DAY     TO IMP-VIS-DAY                              
           MOVE VI-HORA-VIS         TO WS-HOUR-VIS.                             
           MOVE WS-VIS-HOUR         TO IMP-VIS-HOUR                             
           MOVE WS-VIS-MIN          TO IMP-VIS-MIN                              
           MOVE WS-VIS-SEC          TO IMP-VIS-SEC                              
           MOVE VI-TIT-AUT          TO IMP-TITAUT                               
           MOVE VI-HORA-SALIDA      TO WS-HOUR-VIS                              
           MOVE WS-VIS-HOUR         TO IMP-DEP-HOUR                             
           MOVE WS-VIS-MIN          TO IMP-DEP-MIN                              
           MOVE WS-VIS-SEC          TO IMP-DEP-SEC.                             
      *    MOVE ' DATOS INCONSISTENTES ' TO IMP-DET-NOV                         
       6200F-MOVE-DETAIL. EXIT.                                                 
                                                                                
                                                                                
       6250I-PRINT-DETAIL.                                                      
                                                                                
           IF WS-COUNT-LINE GREATER THAN 64 THEN                                
                                                                                
              PERFORM 6500I-PRINT-TITLE THRU                                    
                      6500F-PRINT-TITLE                                         
                                                                                
           END-IF.                                                              
                                                                                
           WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1                         
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL "00"                                     
              DISPLAY "ERROR EN WRITE LISTADO: "  WS-FS-LISTA                   
              SET WS-EOF TO TRUE                                                
                                                                                
           END-IF.                                                      00185900
                                                                                
           ADD 1 TO WS-COUNT-LINE.                                              
                                                                                
           WRITE REG-LISTA FROM IMP-DETAIL-NOV AFTER 1                          
           IF WS-FS-LISTA IS NOT EQUAL "00"                                     
              DISPLAY "ERROR EN WRITE LISTADO: "  WS-FS-LISTA                   
              SET WS-EOF TO TRUE                                                
                                                                                
           END-IF.                                                      00185900
                                                                                
           ADD 1 TO WS-COUNT-LINE.                                              
                                                                                
       6250F-PRINT-DETAIL. EXIT.                                                
                                                                                
                                                                                
       6300I-WRITE-NOTFOUND.                                                    
                                                                                
             WRITE REG-LISTA FROM ERR-NOTFOUND AFTER 1                          
                                                                                
             IF WS-FS-LISTA IS NOT EQUAL TO '00'                                
                                                                                
                DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA                 
                SET WS-EOF TO TRUE                                              
              END-IF.                                                           
              ADD 1 TO WS-COUNT-LINE.                                           
                                                                                
       6300F-WRITE-NOTFOUND. EXIT.                                              
                                                                                
                                                                                
       6450I-ERROR-EMPTY.                                                       
                                                                                
           WRITE REG-LISTA FROM ERR-EMPTY AFTER 1                               
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                                  
                                                                                
              DISPLAY 'ARCHIVO NOVEDAD DE VISITAS VACIO = ' WS-FS-LISTA         
              SET WS-EOF TO TRUE                                                
                                                                                
           END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-LINE.                                              
                                                                                
       6450F-ERROR-EMPTY. EXIT.                                                 
                                                                                
                                                                                
       6500I-PRINT-TITLE.                                                       
                                                                                
      *    COPY TITIMP3.                                                        
                                                                                
SMR        MOVE 5 TO WS-COUNT-LINE.                                             
SMR        MOVE WS-COUNT-PAGE TO WS-NRO-PAGE                                    
                                                                                
                                                                                
                                                                                
SMR        IF WS-FS-LISTA IS NOT EQUAL TO '00'                                  
SMR           DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA                   
SMR           SET WS-EOF TO TRUE                                                
SMR        ELSE                                                                 
SMR           WRITE REG-LISTA FROM WS-FILLED AFTER PAGE                         
SMR        END-IF.                                                              
                                                                                
                                                                                
SMR        IF WS-FS-LISTA IS NOT EQUAL TO '00'                                  
SMR           DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA                   
SMR           SET WS-EOF TO TRUE                                                
SMR        ELSE                                                                 
SMR           WRITE REG-LISTA FROM WS-TITLE-CENTRAL AFTER 1                     
                                                                                
SMR        END-IF.                                                              
                                                                                
                                                                                
SMR        IF WS-FS-LISTA IS NOT EQUAL TO '00'                                  
SMR          DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA                    
SMR           SET WS-EOF TO TRUE                                                
SMR        ELSE                                                                 
SMR           WRITE REG-LISTA FROM WS-TITLE-SECOND AFTER 1                      
SMR        END-IF.                                                              
                                                                                
                                                                                
SMR        IF WS-FS-LISTA IS NOT EQUAL TO '00'                                  
SMR           DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA                   
SMR           SET WS-EOF TO TRUE                                                
SMR        ELSE                                                                 
SMR           WRITE REG-LISTA FROM WS-FILLED AFTER 1                            
SMR        END-IF.                                                              
                                                                                
                                                                                
SMR        IF WS-FS-LISTA IS NOT EQUAL TO '00'                                  
SMR           DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA                   
SMR           SET WS-EOF TO TRUE                                                
SMR        ELSE                                                                 
SMR           WRITE REG-LISTA FROM IMP-SUBTITLE AFTER 1                         
SMR        END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-PAGE.                                              
                                                                                
       6500F-PRINT-TITLE. EXIT.                                                 
                                                                                
                                                                                
       6600I-MOVE-SEP.                                                          
                                                                                
           MOVE '   || '    TO  SEP01.                                          
           MOVE '-'         TO  SEP02.                                          
           MOVE '-'         TO  SEP03.                                          
           MOVE ' || '      TO  SEP04.                                          
           MOVE ':'         TO  SEP05.                                          
           MOVE ':'         TO  SEP06.                                          
           MOVE ' ||  '     TO  SEP07.                                          
           MOVE ':'         TO  SEP08.                                          
           MOVE ':'         TO  SEP09.                                          
           MOVE '  ||   '   TO  SEP10.                                          
           MOVE '   || '    TO  SEP11.                                          
           MOVE ' ||   '    TO  SEP12.                                          
           MOVE '     ||  ' TO  SEP13.                                          
           MOVE '   || '    TO  SEP14.                                          
                                                                                
       6600F-MOVE-SEP. EXIT.                                                    
                                                                                
                                                                                
       7000I-CURR-DATE.                                                         
                                                                                
           MOVE VI-FECHA-VIS TO WS-CURR-DATE                                    
                                                                                
           INITIALIZE LK-DATE.                                                  
           MOVE WS-CURR-YEAR  TO LK-YEAR                                        
           MOVE WS-CURR-MONTH TO LK-MONTH                                       
           MOVE WS-CURR-DAY   TO LK-DAY                                         
                                                                                
           CALL WS-PGMRUFEC USING LK-DATE.                                      
                                                                                
       7000F-CURR-DATE. EXIT.                                                   
                                                                                
                                                                                
       7200I-WRITE-MASTER.                                                      
                                                                                
      * NO SE GRABA UN REGISTRO EN ALU0054.VISITAS.KSDS.VSAM                    
SMR   *     WRITE REG-VISIT FROM REG-CAJA-VIS                                   
                                                                                
SMR   *     EVALUATE WS-FS-VISIT                                                
                                                                                
SMR   *        WHEN 00                                                          
                                                                                
SMR   *            CONTINUE                                                     
                                                                                
SMR   *         WHEN OTHER                                                      
SMR   *             DISPLAY 'ERR GRABAR VISITA' WS-FS-VISIT                     
                                                                                
SMR   *     END-EVALUATE.                                                       
                                                                                
SMR        MOVE VI-TIP-DOC-VIS      TO AT-CS-TIP-DOC                            
SMR        MOVE VI-NRO-DOC-VIS      TO AT-CS-NRO-DOC                            
SMR        MOVE VI-NRO-CAJA-VIS     TO AT-CS-NRO-CAJA                           
SMR        MOVE VI-FECHA-VIS        TO WS-DATE-VIS                              
SMR        MOVE WS-DATE-VIS-YEAR    TO WS-DATE-DB-YEAR                          
SMR        MOVE WS-DATE-VIS-MONTH   TO WS-DATE-DB-MONTH                         
SMR        MOVE WS-DATE-VIS-DAY     TO WS-DATE-DB-DAY                           
SMR        MOVE WS-DATE-DB          TO AT-CS-FECHA-INGRESO                      
SMR   *    MOVE WS-DATE-VIS-YEAR    TO IMP-VIS-YEAR                             
SMR   *    MOVE WS-DATE-VIS-MONTH   TO IMP-VIS-MONTH                            
SMR   *    MOVE WS-DATE-VIS-DAY     TO IMP-VIS-DAY                              
SMR        MOVE VI-HORA-VIS         TO WS-HOUR-VIS                              
SMR        MOVE WS-VIS-HOUR         TO WS-DB-HOUR                               
SMR        MOVE WS-VIS-MIN          TO WS-DB-MIN                                
SMR        MOVE WS-VIS-SEC          TO WS-DB-SEC                                
SMR        MOVE WS-HOUR-DB          TO AT-CS-HORA-INGRESO                       
SMR   *    MOVE WS-VIS-HOUR         TO IMP-VIS-HOUR                             
SMR   *    MOVE WS-VIS-MIN          TO IMP-VIS-MIN                              
SMR   *    MOVE WS-VIS-SEC          TO IMP-VIS-SEC                              
SMR        MOVE VI-TIT-AUT          TO AT-CS-TIP-TITULARIDAD                    
SMR        MOVE VI-HORA-SALIDA      TO WS-HOUR-VIS                              
SMR        MOVE WS-VIS-HOUR         TO WS-DB2-HOUR                              
SMR        MOVE WS-VIS-MIN          TO WS-DB2-MIN                               
SMR        MOVE WS-VIS-SEC          TO WS-DB2-SEC                               
SMR        MOVE WS-HOUR-DB2         TO AT-CS-HORA-SALIDA                        
SMR   *    MOVE WS-VIS-HOUR         TO IMP-DEP-HOUR                             
SMR   *    MOVE WS-VIS-MIN          TO IMP-DEP-MIN                              
SMR   *    MOVE WS-VIS-SEC          TO IMP-DEP-SEC.                             
                                                                                
SMR         EXEC SQL                                                            
                                                                                
SMR           INSERT INTO ALU0054.CSATENC(CS_TIP_DOC,                           
SMR                                   CS_NRO_DOC,                               
SMR                                   CS_NRO_CAJA,                              
SMR                                   CS_FECHA_INGRESO,                         
SMR                                   CS_HORA_INGRESO,                          
SMR                                   CS_TIP_TITULARIDAD,                       
SMR                                   CS_HORA_SALIDA)                           
SMR           VALUES                                                            
                                                                                
SMR               (:AT-CS-TIP-DOC,                                              
SMR                :AT-CS-NRO-DOC,                                              
SMR                :AT-CS-NRO-CAJA,                                             
SMR                :AT-CS-FECHA-INGRESO,                                        
SMR                :AT-CS-HORA-INGRESO,                                         
SMR                :AT-CS-TIP-TITULARIDAD,                                      
SMR                :AT-CS-HORA-SALIDA)                                          
                                                                                
SMR         END-EXEC.                                                           
                                                                                
                                                                                
SMR         EVALUATE SQLCODE                                                    
                                                                                
SMR            WHEN ZEROS                                                       
                                                                                
SMR                CONTINUE                                                     
                                                                                
SMR             WHEN OTHER                                                      
SMR                 DISPLAY 'ERR INSERT VISITA' SQLCODE                         
                    DISPLAY AT-CS-TIP-DOC AT-CS-NRO-DOC AT-CS-NRO-CAJA          
                    DISPLAY AT-CS-FECHA-INGRESO AT-CS-HORA-INGRESO              
                    DISPLAY AT-CS-TIP-TITULARIDAD AT-CS-HORA-SALIDA             
                                                                                
SMR         END-EVALUATE.                                                       
       7200F-WRITE-MASTER. EXIT.                                                
                                                                                
                                                                                
       9999I-END.                                                               
                                                                                
            CLOSE NOVEDAD.                                                      
                                                                                
            IF WS-FS-NOV IS NOT EQUAL '00'                                      
               DISPLAY 'ERROR EN CLOSE NOVEDAD = ' WS-FS-NOV                    
               MOVE 9999 TO RETURN-CODE                                         
               SET WS-EOF TO TRUE                                               
            END-IF.                                                             
                                                                                
SMR   * NO SE CIERRA EL ARCHIVO DADO QUE NO FUE ABIERTO                         
SMR   *     CLOSE RELACION.                                                     
                                                                                
SMR   *     IF WS-FS-RELA IS NOT EQUAL '00'                                     
SMR   *        DISPLAY 'ERROR EN CLOSE NOVEDAD = ' WS-FS-RELA                   
SMR   *        MOVE 9999 TO RETURN-CODE                                         
SMR   *        SET WS-EOF TO TRUE                                               
SMR   *     END-IF.                                                             
                                                                                
                                                                                
            CLOSE LISTADO.                                                      
                                                                                
            IF WS-FS-LISTA IS NOT EQUAL '00'                                    
               DISPLAY 'ERROR EN CLOSE LISTADO = ' WS-FS-LISTA                  
               MOVE 9999 TO RETURN-CODE                                         
               SET WS-EOF TO TRUE                                               
            END-IF.                                                             
                                                                                
                                                                                
SMR   * NO SE CIERRA EL ARCHIVO DADO QUE NO FUE ABIERTO                         
SMR   *     CLOSE VISITA.                                                       
                                                                                
SMR   *     IF WS-FS-VISIT IS NOT EQUAL '00'                                    
SMR   *        DISPLAY 'ERROR EN CLOSE VISITA = ' WS-FS-VISIT                   
SMR   *        MOVE 9999 TO RETURN-CODE                                         
SMR   *        SET WS-EOF TO TRUE                                               
SMR   *     END-IF.                                                             
                                                                                
        9999F-END. EXIT.                                                        

