       CBL TEST                                                                 
       IDENTIFICATION DIVISION.                                                 
SMR    PROGRAM-ID CSLIQDB2.                                                     
       AUTHOR SMKRALJEVIC.                                                      
                                                                                
      ******************************************************************        
      *  SISTEMA DE CAJAS DE SEGURIDAD                                 *        
      *                                                                *        
      *  PROGRAMA LIQUIDADOR COMISIONES                                *        
      *  POR USO DE CAJAS DE SEGURIDAD CON SQL EMBEBIDO                *        
      *                                                                *        
      ******************************************************************        
SMR   *  FECHA || 20/12/2023                                           *        
      ******************************************************************        
                                                                                
       ENVIRONMENT DIVISION.                                                    
       CONFIGURATION SECTION.                                                   
       SPECIAL-NAMES.                                                           
           DECIMAL-POINT IS COMMA.                                              
                                                                                
       INPUT-OUTPUT SECTION.                                                    
       FILE-CONTROL.                                                            
                                                                                
SMR   * SE ELIMINA EL SELECT DEL ARCHIVO ALU0054.CAJAS.KSDS.VSAM                
      * DADO QUE SE REEMPLAZA POR LA TABLA DB2 ALU0054.CSMAES                   
SMR   * LAYOUT FILE CAJAS                                                       
SMR   *    COPY CFSELCAJ.                                                       
                                                                                
SMR   * SE ELIMINA EL SELECT DEL ARCHIVO ALU0054.CAJAS.DESC.KSDS.VSAM           
SMR   * DADO QUE SE REEMPLAZA POR LA TABLA DB2 ALU0054.CSOBSERV                 
                                                                                
SMR   * LAYOUT FILE DESCRIPCION DE CAJAS DE SEGURIDAD                           
SMR   *    SELECT DESCRIPCION ASSIGN TO DDDESCRI                                
SMR   *    ORGANIZATION IS INDEXED                                              
SMR   *    ACCESS MODE IS RANDOM                                                
SMR   *    RECORD KEY IS KEY-BOX-TYPE                                           
SMR   *    FILE STATUS IS WS-FS-DESCRIP.                                        
                                                                                
SMR   * SE ELIMINA LA SELECT DEL ARCHIVO ALU0054.CLIENTE.KSDS.VSAM              
SMR   * DADO QUE SE REEMPLAZA POR LA TABLA DB2 ALU0054.CSCLIENT                 
                                                                                
SMR   * LAYOUT FILE CLIENTE/PERSONA                                             
SMR   *    COPY CFSELCLI.                                                       
                                                                                
SMR   * SE ELIMINA LA SELECT DEL ARCHIVO ALU0054.RELACION.KSDS.VSAM             
SMR   * DADO QUE SE REEMPLAZA POR LA TABLA DB2 ALU0054.CSALTER                  
                                                                                
SMR   * LAYOUT FILE RELACION CLIENTE/CAJA                                       
SMR   *    COPY CFSELREL.                                                       
                                                                                
      * LAYOUT FILE LISTADO LIQUIDACIÛN COMISIONES DE CAJAS DE SEGURIDAD        
                                                                                
           SELECT LISTADO ASSIGN DDLISTA                                        
               FILE STATUS IS WS-FS-LISTA.                                      
                                                                                
      * LAYOUT FILE LIQUIDACION COMISIONES DE CAJAS DE SEGURIDAD                
                                                                                
           SELECT LIQUIDACION ASSIGN TO DDLIQUI                                 
               FILE STATUS IS WS-FS-LIQUI.                                      
                                                                                
      * LAYOUT FILE IMPRESION LISTADO COMISIONES A DEBITAR                      
                                                                                
           SELECT IMPRESION ASSIGN TO DDIMPRE                                   
               FILE STATUS IS WS-FS-IMPRE.                                      
                                                                                
                                                                                
       DATA DIVISION.                                                           
       FILE SECTION.                                                            
                                                                                
SMR   * SE ELIMINA LA FD DEL ARCHIVO ALU0054.CAJAS.KSDS.VSAM                    
SMR   * DADO QUE SE REEMPLAZA POR LA TABLA DB2 ALU0054.CSMAES                   
                                                                                
SMR   *FD CAJA.                                                                 
SMR   *COPY CFDFCAJ.                                                            
                                                                                
SMR   * SE ELIMINA LA FD DEL ARCHIVO ALU0054.CAJAS.DESC.KSDS.VSAM               
SMR   * DADO QUE SE REEMPLAZA POR LA TABLA DB2 ALU0054.CSOBSERV                 
                                                                                
SMR   *FD DESCRIPCION.                                                          
SMR   *01 REG-DESCRIP.                                                          
SMR   *   03 KEY-BOX-TYPE        PIC X(03).                                     
SMR   *   03 FILLER              PIC X(77).                                     
                                                                                
SMR   * SE ELIMINA LA FD DEL ARCHIVO ALU0054.CLIENTE.KSDS.VSAM                  
SMR   * DADO QUE SE REEMPLAZA POR LA TABLA DB2 ALU0054.CSCLIENT                 
                                                                                
SMR   *FD CLIENTE.                                                              
SMR   *COPY CFDFCLI.                                                            
                                                                                
SMR   * SE ELIMINA LA FD DEL ARCHIVO ALU0054.RELACION.KSDS.VSAM                 
SMR   * DADO QUE SE REEMPLAZA POR LA TABLA DB2 ALU0054.CSALTER                  
                                                                                
SMR   *FD RELACION.                                                             
SMR   *COPY CFDFREL.                                                            
                                                                                
       FD LIQUIDACION                                                           
           BLOCK CONTAINS 0 RECORDS                                             
           RECORDING MODE IS F.                                                 
                                                                                
       01 REG-LIQUI              PIC X(80).                                     
                                                                                
       FD LISTADO                                                               
           BLOCK CONTAINS 0 RECORDS                                             
           RECORDING MODE IS F.                                                 
                                                                                
       01 REG-LISTA              PIC X(80).                                     
                                                                                
       FD IMPRESION                                                             
           BLOCK CONTAINS 0 RECORDS                                             
           RECORDING MODE IS F.                                                 
                                                                                
       01 REG-IMPRE              PIC X(132).                                    
                                                                                
                                                                                
      ******************************************************************        
                                                                                
       WORKING-STORAGE SECTION.                                                 
                                                                                
      ******************************************************************        
       77 FILLER          PIC X(26) VALUE '* BEGIN WORKING-STORAGE *'.          
       77 FILLER          PIC X(26) VALUE '* CODIGOS RETORNO FILES  *'.         
                                                                                
       77 WS-COUNT-LINE   PIC 99             VALUE 68.                          
       77 WS-COUNT-PAGE   PIC 99             VALUE 01.                          
                                                                                
                                                                                
      ********************* FILE STATUS ********************************        
                                                                                
SMR   * NO SE CONTROLA EL FILE STATUS DE LOS ARCHIVOS REEMPLAZADOS              
                                                                                
SMR   *77 WS-FS-DESCRIP   PIC XX    VALUE SPACES.                               
SMR   *77 WS-FS-BOX       PIC XX    VALUE SPACES.                               
SMR   *77 WS-FS-CLI       PIC XX    VALUE SPACES.                               
SMR   *77 WS-FS-RELA      PIC XX    VALUE SPACES.                               
                                                                                
       77 WS-FS-LIQUI     PIC XX    VALUE SPACES.                               
       77 WS-FS-LISTA     PIC XX    VALUE SPACES.                               
       77 WS-FS-IMPRE     PIC XX    VALUE SPACES.                               
       77 WS-SYSIN        PIC 9     VALUE ZEROS.                                
       77 WS-CODE-DEB     PIC 9(03) VALUE 300.                                  
                                                                                
      ********************** END READ **********************************        
       01  WS-END-READ      PIC X.                                              
           88 WS-EOF                  VALUE 'Y'.                                
           88 WS-NOT-EOF              VALUE 'N'.                                
                                                                                
       01  WS-STATUS-ERROR  PIC X.                                              
           88  WS-SI-ERROR            VALUE 'Y'.                                
           88  WS-NO-ERROR            VALUE 'N'.                                
                                                                                
                                                                                
      **********************               *****************************        
                                                                                
       77 WS-VALID-RECORD   PIC X.                                              
          88 WS-VALID                 VALUE 'Y'.                                
          88 WS-NOT-VALID             VALUE 'N'.                                
                                                                                
       77 WS-SEARCH-DATA    PIC X.                                              
          88 WS-SEARCH-OK             VALUE 'Y'.                                
          88 WS-SEARCH-NOK            VALUE 'N'.                                
                                                                                
       77 WS-SEARCH-RECORD  PIC X.                                              
          88 WS-FOUND                 VALUE 'Y'.                                
          88 WS-NOT-FOUND             VALUE 'N'.                                
                                                                                
       77 WS-CHANGE         PIC X.                                              
          88 WS-CHANGED               VALUE 'Y'.                                
          88 WS-NO-CHANGED            VALUE 'N'.                                
                                                                                
       77 WS-READING        PIC X.                                              
          88 WS-READ                  VALUE 'Y'.                                
          88 WS-NOT-READ              VALUE 'N'.                                
                                                                                
                                                                                
      ********************** ACCEPTED DATE *****************************        
                                                                                
       01 WS-DATE-ACCEPT.                                                       
          03 WS-ACC-YEAR               PIC 9(2).                                
          03 WS-ACC-MONTH              PIC 9(2).                                
          03 WS-ACC-DAY                PIC 9(2).                                
                                                                                
       01 WS-CENTURY.                                                           
          03 WS-CENT                   PIC 9(2)       VALUE 20.                 
          03 WS-CENT-YEAR              PIC 9(2).                                
                                                                                
       01 WS-FILLED-BLANK              PIC X(133)     VALUE ALL ' '.            
                                                                                
       01 WS-DATES                     PIC 9(08)      VALUE ZEROS.              
                                                                                
       01 WS-DATE.                                                              
          03 WS-DATE-YEAR              PIC 9(04)      VALUE ZEROS.              
          03 WS-DATE-MONTH             PIC 9(02)      VALUE ZEROS.              
          03 WS-DATE-DAY               PIC 9(02)      VALUE ZEROS.              
                                                                                
       01 WS-DATE1.                                                             
          03 WS-DATE1-YEAR              PIC 9(04)      VALUE ZEROS.             
          03 FILLER                    PIC X          VALUE '-'.                
          03 WS-DATE1-MONTH             PIC 9(02)      VALUE ZEROS.             
          03 FILLER                    PIC X          VALUE '-'.                
          03 WS-DATE1-DAY               PIC 9(02)      VALUE ZEROS.             
                                                                                
       01 WS-DATE2.                                                             
          03 WS-DATE2-YEAR              PIC 9(04)      VALUE ZEROS.             
          03 WS-DATE2-MONTH             PIC 9(02)      VALUE ZEROS.             
          03 WS-DATE2-DAY               PIC 9(02)      VALUE ZEROS.             
                                                                                
       01 WS-DATE3                      PIC 9(08)      VALUE ZEROS.             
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
SMR       03 FILLER             PIC X(10)  VALUE 'PAGINA N∞ '.                  
SMR       03 WS-NRO-PAGE        PIC 9(02)  VALUE ZEROS.                         
SMR       03 FILLER             PIC X(02)  VALUE ' *'.                          
                                                                                
SMR   * SE ELIMINAN LAS COPYS DE LOS ARCHIVOS REEMPLAZADOS                      
                                                                                
SMR   * COPY CSRELAC.                                                           
SMR   * COPY CSCAJA.                                                            
SMR   * COPY CSCLIEN.                                                           
SMR   * COPY CSDESC.                                                            
                                                                                
SMR   * COPY CSLIQUI.                                                           
                                                                                
SMR    01  REG-LIQUIDACION.                                                     
SMR        03  LI-NRO-CLI            PIC 9(03).                                 
SMR        03  LI-NRO-CTA            PIC 9(05).                                 
SMR        03  LI-NRO-COD            PIC 9(03).                                 
SMR        03  LI-IMPORTE            PIC 9(09)V99.                              
SMR        03  LI-FECHA              PIC 9(08).                                 
SMR        03  FILLER                PIC X(50).                                 
                                                                                
SMR   * COPY CSLISLIQ.                                                          
                                                                                
SMR    01  REG-LIS-LIQ.                                                         
SMR        03  LIS-TIPDOC-LIQ        PIC X(2).                                  
SMR        03  LIS-NRODOC-LIQ        PIC 9(11).                                 
SMR        03  LIS-NROCLI-LIQ        PIC 9(03).                                 
SMR        03  LIS-NROBOX-LIQ        PIC 9(03).                                 
SMR        03  LIS-TIPBOX-LIQ        PIC X(03).                                 
SMR        03  LIS-NROCTA-LIQ        PIC 9(05).                                 
SMR        03  LIS-NROCOD-LIQ        PIC 9(03).                                 
SMR        03  LIS-BONIF-LIQ         PIC 9(03).                                 
SMR        03  LIS-IMPORTE-LIQ       PIC 9(09)V99.                              
SMR        03  LIS-FECHA-LIQ         PIC 9(08).                                 
SMR        03  FILLER                PIC X(28).                                 
                                                                                
      ********************* AREA SQL ***********************************        
                                                                                
       77  WS-SQLCODE    PIC +++999 USAGE DISPLAY VALUE ZEROS.                  
       77  NOT-FOUND     PIC S9(9) COMP VALUE  +100.                            
                                                                                
             EXEC SQL                                                           
                INCLUDE SQLCA                                                   
             END-EXEC.                                                          
                                                                                
             EXEC SQL                                                           
                INCLUDE CSALTER                                                 
             END-EXEC.                                                          
                                                                                
             EXEC SQL                                                           
                INCLUDE CSOBSERV                                                
             END-EXEC.                                                          
                                                                                
             EXEC SQL                                                           
                INCLUDE CSMAES                                                  
             END-EXEC.                                                          
                                                                                
             EXEC SQL                                                           
                INCLUDE CSCLI                                                   
             END-EXEC.                                                          
                                                                                
             EXEC SQL                                                           
                DECLARE CUR-RELA CURSOR                                         
                FOR                                                             
                SELECT CS_TIP_DOC,                                              
                       CS_NRO_DOC,                                              
                       CS_NRO_CAJA,                                             
                       CS_TIP_CUENTA,                                           
                       CS_NRO_CUENTA,                                           
                       CS_TIP_DOC_AUT,                                          
                       CS_NRO_DOC_AUT,                                          
                       CS_POR_BONIF_COMI,                                       
                       CS_FEC_ALTA                                              
                FROM ALU0054.CSALTER                                            
             END-EXEC.                                                          
      ********************* LAYOUT IMPRESION ***************************        
                                                                                
       01 IMP-SUBTITLE.                                                         
          03 FILLER          PIC X(12) VALUE '|| TIPDOC ||'.                    
          03 FILLER          PIC X(15) VALUE '    NRODOC   ||'.                 
          03 FILLER          PIC X(10) VALUE ' NROCLI ||'.                      
          03 FILLER          PIC X(11) VALUE ' ID CAJA ||'.                     
          03 FILLER          PIC X(13) VALUE ' TIPO CAJA ||'.                   
          03 FILLER          PIC X(10) VALUE ' NROCTA ||'.                      
          03 FILLER          PIC X(10) VALUE ' CODDEB ||'.                      
          03 FILLER          PIC X(09) VALUE ' BONIF ||'.                       
          03 FILLER          PIC X(19) VALUE '     IMPORTE     ||'.             
          03 FILLER          PIC X(15) VALUE '    FECDEB   ||'.                 
          03 FILLER          PIC X(22) VALUE SPACES.                            
                                                                                
                                                                                
       01 IMP-DETAIL.                                                           
          03 SEP00               PIC X(05)     VALUE '||   '.                   
          03 IMP-TIPDOC          PIC X(02)     VALUE SPACES.                    
          03 SEP01               PIC X(06)     VALUE '   || '.                  
          03 IMP-NRODOC          PIC 9(11)     VALUE ZEROS.                     
          03 SEP02               PIC X(06)     VALUE ' ||   '.                  
          03 IMP-NROCLI          PIC 9(03)     VALUE ZEROS.                     
          03 SEP03               PIC X(07)     VALUE '  ||   '.                 
          03 IMP-NROBOX          PIC 9(03)     VALUE ZEROS.                     
          03 SEP04               PIC X(10)     VALUE '   ||     '.              
          03 IMP-BOXTYPE         PIC X(03)     VALUE SPACES.                    
          03 SEP05               PIC X(07)     VALUE '   ||  '.                 
          03 IMP-NROCTA          PIC 9(05)     VALUE ZEROS.                     
          03 SEP06               PIC X(06)     VALUE ' ||   '.                  
          03 IMP-NROCOD          PIC 9(03)     VALUE ZEROS.                     
          03 SEP07               PIC X(06)     VALUE '  ||  '.                  
          03 IMP-BONIF           PIC 9(03)     VALUE ZEROS.                     
          03 SEP08               PIC X(07)     VALUE '  ||   '.                 
          03 IMP-IMPORTE         PIC Z(09),ZZZ VALUE ZEROS.                     
          03 SEP09               PIC X(05)     VALUE ' ||  '.                   
          03 IMP-FEC-DEB.                                                       
             05 IMP-DEB-DAY      PIC 9(02)     VALUE ZEROS.                     
             05 SEP010           PIC X         VALUE '-'.                       
             05 IMP-DEB-MONTH    PIC 9(02)     VALUE ZEROS.                     
             05 SEP11            PIC X         VALUE '-'.                       
             05 IMP-DEB-YEAR     PIC 9(04)     VALUE ZEROS.                     
          03 SEP12               PIC X(03)     VALUE ' ||'.                     
                                                                                
      ********************** PGMRUT *************************************       
       01  WS-PGMRUT                   PIC X(8)     VALUE 'PGMRUT'.             
                                                                                
                                                                                
       01  WS-CURR-DATE.                                                        
           02 WS-CURR-YEAR          PIC 9(4).                                   
           02 WS-CURR-MONTH         PIC 9(2).                                   
           02 WS-CURR-DAY           PIC 9(2).                                   
                                                                                
      ******************************************************************        
                                                                                
SMR    01 WS-NROCAJA             PIC S9(3)V  USAGE COMP-3.                      
SMR    01 WS-TIPDOC              PIC X(2).                                      
SMR    01 WS-NRODOC              PIC S9(11)V USAGE COMP-3.                      
SMR    01 WS-CLINRO              PIC S9(3)V  USAGE COMP-3.                      
SMR    01 WS-AUT-NDOC            PIC X(2).                                      
SMR    01 WS-AUT-TDOC            PIC S9(11)V USAGE COMP-3.                      
SMR    01 WS-BONIF               PIC S9(3)V  USAGE COMP-3.                      
SMR    01 WS-NROCUENTA           PIC S9(5)V  USAGE COMP-3.                      
                                                                                
      ******************************************************************        
       LINKAGE SECTION.                                                         
       01 LK1-AREA.                                                             
          03 LK-DATE.                                                           
             05 LK-YEAR   PIC 9999.                                             
             05 LK-MONTH  PIC 99.                                               
             05 LK-DAY    PIC 99.                                               
          03 FILLER       PIC X(22).                                            
                                                                                
                                                                                
      ******************************************************************        
       PROCEDURE DIVISION USING LK1-AREA.                                       
      ******************************************************************        
                                                                                
                                                                                
      ******************************************************************        
      *  CUERPO PRINCIPAL DEL PROGRAMA                                 *        
      ******************************************************************        
       MAIN-PROGRAM-BEGIN.                                                      
                                                                                
           PERFORM 1000I-BEGIN THRU                                             
                   1000F-BEGIN.                                                 
                                                                                
           PERFORM 2000I-PROCESS THRU                                           
                   2000F-PROCESS UNTIL WS-EOF.                                  
                                                                                
           PERFORM 9999I-END THRU                                               
                   9999F-END.                                                   
                                                                                
       MAIN-PROGRAM-FINAL.                                                      
                                                                                
           GOBACK.                                                              
                                                                                
                                                                                
      ******************************************************************        
      * BEGIN OPEN FILES AND FIRST READ                                *        
      ******************************************************************        
                                                                                
       1000I-BEGIN.                                                             
SMR   *    SET WS-NOT-READ TO TRUE.                                             
                                                                                
      * TOMA LA FECHA DEL SISTEMA                                               
                                                                                
           ACCEPT WS-DATE-ACCEPT FROM DATE.                                     
                                                                                
                                                                                
      * SYSIN DEL JCL, PERIODO DE LIQUIDACION 0,1,2,3.4                         
                                                                                
           ACCEPT WS-SYSIN FROM SYSIN.                                          
                                                                                
                                                                                
           MOVE SPACES TO LK-DATE.                                              
                                                                                
           MOVE WS-ACC-YEAR    TO WS-CENT-YEAR                                  
           MOVE WS-CENTURY     TO LK-YEAR                                       
           MOVE WS-ACC-MONTH   TO LK-MONTH.                                     
                                                                                
           MOVE WS-CENTURY     TO LK-YEAR                                       
                                                                                
                                                                                
      * LLAMADA A RUTINA DE FECHA PARA OBTENER ULTIMO DIA DEL MES               
           CALL WS-PGMRUT USING LK-DATE.                                        
                                                                                
           IF RETURN-CODE    EQUAL    05                                        
              DISPLAY  'ERROR RUTINA FECHA: 05'                                 
           END-IF.                                                              
                                                                                
                                                                                
           SET WS-NOT-EOF TO TRUE.                                              
                                                                                
      * LA FECHA DEVUELTA ES LA FECHA DEL LISTADO DE IMPRESION                  
                                                                                
           MOVE LK-DAY   TO WS-DAY                                              
           MOVE LK-MONTH TO WS-MONTH                                            
           MOVE LK-YEAR  TO WS-YEAR                                             
                                                                                
                                                                                
      * APERTURA DE LOS ARCHIVOS NECESARIOS PARA EL PROGRAMA                    
                                                                                
SMR   * NO SE ABREN LOS ARCHIVOS REEMPLAZADOS POR TABLAS DB2                    
                                                                                
SMR   *    OPEN INPUT DESCRIPCION.                                              
                                                                                
SMR   *    IF WS-FS-DESCRIP IS NOT EQUAL '00'                                   
                                                                                
SMR   *       DISPLAY 'ERROR EN OPEN NOVEDAD = ' WS-FS-DESCRIP                  
SMR   *       MOVE 9999 TO RETURN-CODE                                          
SMR   *       SET WS-EOF TO TRUE                                                
                                                                                
SMR   *    END-IF.                                                              
                                                                                
                                                                                
SMR   *    OPEN INPUT CAJA.                                                     
                                                                                
SMR   *    IF WS-FS-BOX IS NOT EQUAL '00'                                       
SMR   *       DISPLAY 'ERROR EN OPEN NOVEDAD = ' WS-FS-BOX                      
SMR   *       MOVE 9999 TO RETURN-CODE                                          
SMR   *       SET WS-EOF TO TRUE                                                
                                                                                
SMR   *    END-IF.                                                              
                                                                                
                                                                                
SMR   *    OPEN INPUT CLIENTE.                                                  
                                                                                
SMR   *    IF WS-FS-CLI IS NOT EQUAL '00'                                       
SMR   *       DISPLAY 'ERROR EN OPEN NOVEDAD = ' WS-FS-CLI                      
SMR   *       MOVE 9999 TO RETURN-CODE                                          
SMR   *       SET WS-EOF TO TRUE                                                
                                                                                
SMR   *    END-IF.                                                              
                                                                                
                                                                                
SMR   *     OPEN INPUT RELACION                                                 
                                                                                
SMR   *       IF WS-FS-RELA IS NOT EQUAL '00'                                   
SMR   *          DISPLAY 'ERROR EN OPEN NOVEDAD = ' WS-FS-RELA                  
SMR   *          MOVE 9999 TO RETURN-CODE                                       
SMR   *          SET WS-EOF TO TRUE                                             
                                                                                
SMR   *     END-IF.                                                             
                                                                                
                                                                                
           OPEN OUTPUT LIQUIDACION.                                             
                                                                                
           IF WS-FS-LIQUI IS NOT EQUAL '00'                                     
              DISPLAY 'ERROR EN OPEN NOVEDAD = ' WS-FS-LIQUI                    
              MOVE 9999 TO RETURN-CODE                                          
              SET WS-EOF TO TRUE                                                
                                                                                
           END-IF.                                                              
                                                                                
                                                                                
           OPEN OUTPUT LISTADO.                                                 
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL '00'                                     
              DISPLAY 'ERROR EN OPEN LISTADO = ' WS-FS-LISTA                    
              MOVE 9999 TO RETURN-CODE                                          
              SET WS-EOF TO TRUE                                                
                                                                                
           END-IF.                                                              
                                                                                
           OPEN OUTPUT IMPRESION.                                               
                                                                                
           IF WS-FS-IMPRE IS NOT EQUAL '00'                                     
              DISPLAY 'ERROR EN OPEN LISTADO = ' WS-FS-IMPRE                    
              MOVE 9999 TO RETURN-CODE                                          
              SET WS-EOF TO TRUE                                                
                                                                                
           END-IF.                                                              
                                                                                
SMR   ******************************************************************        
SMR   *                                                                *        
SMR   * APERTURA DEL CURSOR DE RELACIONES                              *        
SMR   *                                                                *        
SMR   ******************************************************************        
                                                                                
SMR        EXEC SQL                                                             
SMR         OPEN CUR-RELA                                                       
SMR        END-EXEC.                                                            
           DISPLAY '***** ' SQLCODE                                             
SMR        IF SQLCODE NOT EQUAL ZEROS                                           
SMR           MOVE SQLCODE   TO WS-SQLCODE                                      
SMR           DISPLAY 'ERROR OPEN CURSOR RELACION     = ' WS-SQLCODE            
SMR        END-IF.                                                              
                                                                                
           MOVE 'LISTADO DE COMISIONES A DEBITAR POR CAJA DE SEGURIDAD'         
                           TO WS-NAME-LIS.                                      
SMR        MOVE 'CSLIQDB2' TO WS-NAME-PGM.                                      
                                                                                
           PERFORM 6500I-PRINT-TITLE THRU                                       
                   6500F-PRINT-TITLE.                                           
                                                                                
       1000F-BEGIN. EXIT.                                                       
                                                                                
                                                                                
       2000I-PROCESS.                                                           
            DISPLAY '2000I-PROCESS'.                                            
SMR   * NO SE LEE EL ARCHIVO DE RELACION SE ACCEDE A LA TABLA DB2               
                                                                                
      * LECTURA DEL ARCHIVO DE RELACION EN REGISTRO DE LA COPY CSRELAC          
                                                                                
SMR   *    READ RELACION INTO CR-RELA .                                         
SMR   *    EVALUATE WS-FS-RELA                                                  
SMR   *    WHEN '00'                                                            
SMR   *         SET WS-READ TO TRUE                                             
                                                                                
SMR   * LECTURA SECUENCIAL DE LAS FILAS DEL CURSOR                              
SMR   * RECUPERADAS DE LA TABLA DB2 CSALTER                                     
                                                                                
SMR        EXEC SQL                                                             
SMR           FETCH CUR-RELA                                                    
SMR           INTO :AL-CS-TIP-DOC,                                              
SMR                :AL-CS-NRO-DOC,                                              
SMR                :AL-CS-NRO-CAJA,                                             
SMR                :AL-CS-TIP-CUENTA,                                           
SMR                :AL-CS-NRO-CUENTA,                                           
SMR                :AL-CS-TIP-DOC-AUT,                                          
SMR                :AL-CS-NRO-DOC-AUT,                                          
SMR                :AL-CS-POR-BONIF-COMI,                                       
SMR                :AL-CS-FEC-ALTA                                              
SMR        END-EXEC.                                                            
                                                                                
                                                                                
                                                                                
SMR        EVALUATE SQLCODE                                                     
                                                                                
SMR        WHEN ZEROS                                                           
                                                                                
SMR        MOVE AL-CS-NRO-CAJA      TO WS-NROCAJA                               
SMR        MOVE AL-CS-TIP-DOC       TO WS-TIPDOC                                
SMR        MOVE AL-CS-NRO-DOC       TO WS-NRODOC                                
SMR        MOVE AL-CS-TIP-DOC-AUT   TO WS-AUT-TDOC                              
SMR        MOVE AL-CS-NRO-DOC-AUT   TO WS-AUT-NDOC                              
SMR        MOVE AL-CS-POR-BONIF-COMI TO WS-BONIF                                
SMR        MOVE AL-CS-NRO-CUENTA         TO WS-NROCUENTA                        
                                                                                
      * PARRAFO PARA BUSCAR CLIENTE DEL BANCO EN PERSONA                        
                PERFORM 2100I-SEARCH-CUST THRU                                  
                        2100F-SEARCH-CUST                                       
                                                                                
                                                                                
      * PARRAFO PARA BUSCAR CAJA DE SEGURIDAD EN CAJAS                          
                                                                                
                PERFORM 2200I-SEARCH-BOX THRU                                   
                        2200F-SEARCH-BOX                                        
                                                                                
      * PARRAFO QUE IMPRIME LOS DETALLES DEL REGISTRO ENCONTRADO                
                                                                                
                PERFORM 6250I-PRINT-DETAIL THRU                                 
                        6250F-PRINT-DETAIL                                      
                                                                                
      * PARRAFO QUE GRABA EN LOS ARCHIVOS EL DETALLE DEL REGISTRO               
                                                                                
                PERFORM 7200I-WRITE-MASTER                                      
                        THRU 7200F-WRITE-MASTER                                 
                                                                                
SMR   *    WHEN '10'                                                            
SMR   *          IF WS-NOT-READ                                                 
SMR   *         DISPLAY 'NO LEIDO'                                              
SMR   *       END-IF                                                            
SMR   *         DISPLAY '* ERROR: RELACION NO ENCONTRADA'                       
SMR   *         SET WS-EOF TO TRUE                                              
SMR   *    WHEN OTHER                                                           
SMR   *         DISPLAY '* ERROR EN LECTURA RELACION = ' WS-FS-RELA             
                                                                                
SMR   *    END-EVALUATE.                                                        
                                                                                
SMR        WHEN +100                                                            
                                                                                
SMR             SET WS-EOF TO TRUE                                              
                                                                                
SMR        WHEN OTHER                                                           
                                                                                
SMR             DISPLAY 'ERROR EN FETCH CURSOR RELACION = ' WS-SQLCODE          
                                                                                
SMR        END-EVALUATE.                                                        
                                                                                
       2000F-PROCESS. EXIT.                                                     
                                                                                
                                                                                
      * BUSCA CLIENTE DEL BANCO EN TABLA ALU0054.CSCLIENT                       
                                                                                
       2100I-SEARCH-CUST.                                                       
                                                                                
SMR   * NO SE BUSCA EN ALU0054.CLIENTE.KSDS.VSAM                                
                                                                                
SMR   *    MOVE CR-TIP-DOC TO KEY-TIPDOC                                        
SMR   *    MOVE CR-NRO-DOC TO KEY-NRODOC                                        
                                                                                
      * LECTURA ARCHIVO PERSONA CON COPY CSCLIEN                                
                                                                                
SMR   *    READ CLIENTE INTO REG-CLIENTE                                        
SMR   *         KEY IS KEY-CLI                                                  
                                                                                
SMR   *         INVALID KEY                                                     
                                                                                
SMR   *            DISPLAY '* ERROR: CLIENTE NO ENCONTRADO'                     
                                                                                
SMR   *         NOT INVALID KEY                                                 
                                                                                
SMR   *           MOVE CLI-TIP-DOC TO LIS-TIPDOC-LIQ                            
SMR   *                               IMP-TIPDOC                                
                                                                                
SMR   *             MOVE CLI-NRO-DOC TO LIS-NRODOC-LIQ                          
SMR   *                               IMP-NRODOC                                
                                                                                
SMR   *             MOVE CLI-CLI-NRO TO LI-NRO-CLI                              
SMR   *                                 LIS-NROCLI-LIQ                          
SMR   *                                 IMP-NROCLI.                             
                                                                                
SMR        EXEC SQL                                                             
                                                                                
SMR          SELECT  CS_CLI_TDOC,CS_CLI_NDOC, CS_CLI_NRO                        
                                                                                
SMR          INTO :WS-CS-CLI-TDOC,                                              
SMR               :WS-CS-CLI-NDOC,                                              
SMR               :WS-CS-CLI-NRO                                                
                                                                                
SMR          FROM ALU0054.CSCLIENT                                              
SMR          WHERE CS_CLI_TDOC  = :WS-TIPDOC AND                                
SMR                CS_CLI_NDOC  = :WS-NRODOC                                    
                                                                                
SMR        END-EXEC.                                                            
                                                                                
SMR        MOVE SQLCODE  TO WS-SQLCODE                                          
                                                                                
SMR        EVALUATE TRUE                                                        
                                                                                
SMR        WHEN SQLCODE EQUAL ZEROS                                             
                                                                                
SMR             SET WS-FOUND TO TRUE                                            
                                                                                
SMR                 MOVE WS-CS-CLI-TDOC TO LIS-TIPDOC-LIQ                       
SMR                                   IMP-TIPDOC                                
                                                                                
SMR                 MOVE WS-CS-CLI-NDOC TO LIS-NRODOC-LIQ                       
SMR                                   IMP-NRODOC                                
                                                                                
SMR                 MOVE WS-CS-CLI-NRO  TO LI-NRO-CLI                           
SMR                                     LIS-NROCLI-LIQ                          
SMR                                    IMP-NROCLI                               
SMR        WHEN SQLCODE EQUAL +100                                              
                                                                                
SMR             SET WS-NOT-FOUND TO TRUE                                        
SMR             DISPLAY 'NO SE HALLO EL CLIENTE ' WS-TIPDOC WS-NRODOC           
                                                                                
                                                                                
SMR         WHEN OTHER                                                          
                                                                                
SMR              MOVE SQLCODE  TO WS-SQLCODE                                    
SMR              DISPLAY 'ERROR SEARCH CLIENTE '   WS-SQLCODE                   
SMR              SET WS-EOF TO TRUE                                             
                                                                                
SMR         END-EVALUATE.                                                       
                                                                                
       2100F-SEARCH-CUST. EXIT.                                                 
                                                                                
                                                                                
                                                                                
       2200I-SEARCH-BOX.                                                        
                                                                                
SMR   *    MOVE CR-NRO-CAJA TO KEY-BOX                                          
                                                                                
SMR   * LECTURA ARCHIVO CAJAS CON COPY CSCAJA                                   
                                                                                
SMR   *    READ CAJA INTO CS-CAJA                                               
SMR   *         KEY IS KEY-BOX                                                  
                                                                                
SMR   *         INVALID KEY                                                     
                                                                                
SMR   *            DISPLAY '* ERROR: CAJA NO ENCONTRADA'                        
                                                                                
SMR   *         NOT INVALID KEY                                                 
                                                                                
SMR   *             PERFORM 2300I-SEARCH-TYPE THRU                              
SMR   *                     2300F-SEARCH-TYPE                                   
                                                                                
SMR   *             MOVE CS-CLAVE TO LIS-NROBOX-LIQ                             
      *                              IMP-NROBOX .                               
                                                                                
                                                                                
SMR   *             CONTINUE                                                    
                                                                                
      * BUSCA LA CAJA DE SEGURIDAD EN TABLA DB2 ALU0054.CSMAES                  
                                                                                
SMR        EXEC SQL                                                             
                                                                                
SMR          SELECT CS_TIP_CAJA                                                 
SMR          INTO :MA-CS-TIP-CAJA                                               
SMR          FROM ALU0054.CSMAES                                                
SMR          WHERE CS_NRO_CAJA = :WS-NROCAJA                                    
                                                                                
SMR        END-EXEC.                                                            
                                                                                
SMR        MOVE SQLCODE  TO WS-SQLCODE                                          
                                                                                
SMR        EVALUATE TRUE                                                        
                                                                                
SMR        WHEN SQLCODE EQUAL ZEROS                                             
                                                                                
SMR          PERFORM 2300I-SEARCH-TYPE THRU                                     
SMR                  2300F-SEARCH-TYPE                                          
                                                                                
SMR          MOVE AL-CS-NRO-CAJA TO LIS-NROBOX-LIQ                              
                                     IMP-NROBOX                                 
                                                                                
SMR        WHEN SQLCODE EQUAL +100                                              
                                                                                
SMR          DISPLAY '* ERROR: CAJA NO ENCONTRADA'                              
                                                                                
SMR          SET WS-EOF TO TRUE                                                 
                                                                                
SMR        WHEN OTHER                                                           
                                                                                
SMR           DISPLAY 'ERROR SEARCH BOX: '   WS-SQLCODE                         
SMR           SET WS-EOF TO TRUE                                                
                                                                                
SMR           END-EVALUATE.                                                     
                                                                                
       2200F-SEARCH-BOX. EXIT.                                                  
                                                                                
                                                                                
SMR   * BUSCA EL TIPO DE CAJA EN LA TABLA DB2 CSOBSERV                          
                                                                                
       2300I-SEARCH-TYPE.                                                       
                                                                                
SMR   *    MOVE CS-TIP-CAJA TO KEY-BOX-TYPE                                     
                                                                                
      * LECTURA ARCHIVO DESCRIPCION CON COPY CSDESC                             
                                                                                
SMR   *    READ DESCRIPCION INTO CD-CAJA                                        
      *         KEY IS KEY-BOX                                                  
                                                                                
SMR   *         INVALID KEY                                                     
                                                                                
SMR   *             DISPLAY '* ERROR: DESCRIPCION NO ENCONTRADA'                
                                                                                
SMR   *         NOT INVALID KEY                                                 
                                                                                
SMR   *            MOVE CS-TIP-CAJA TO LIS-TIPBOX-LIQ                           
SMR   *                                IMP-BOXTYPE                              
                                                                                
SMR   *            MOVE CR-PORC-BONIF-COMI TO LIS-BONIF-LIQ                     
                                                                                
SMR   *            MOVE LI-FECHA TO WS-DATE                                     
                                                                                
SMR        EXEC SQL                                                             
                                                                                
SMR          SELECT CS_COMI                                                     
SMR          INTO :OB-CS-COMI                                                   
SMR          FROM ALU0054.CSOBSERV                                              
SMR          WHERE CS_TIP_CAJA  =  :MA-CS-TIP-CAJA                              
                                                                                
SMR        END-EXEC.                                                            
                                                                                
SMR        MOVE SQLCODE  TO WS-SQLCODE                                          
                                                                                
SMR        EVALUATE TRUE                                                        
                                                                                
SMR        WHEN SQLCODE EQUAL ZEROS                                             
                                                                                
SMR                MOVE MA-CS-TIP-CAJA  TO LIS-TIPBOX-LIQ                       
SMR                                        IMP-BOXTYPE                          
                                                                                
SMR                MOVE AL-CS-POR-BONIF-COMI TO LIS-BONIF-LIQ                   
                                                                                
SMR                MOVE LI-FECHA TO WS-DATE                                     
                                                                                
SMR                MOVE AL-CS-FEC-ALTA TO WS-DATE1                              
                                                                                
SMR                MOVE WS-DATE1-YEAR  TO WS-DATE2-YEAR                         
SMR                MOVE WS-DATE1-MONTH TO WS-DATE2-MONTH                        
SMR                MOVE WS-DATE1-DAY   TO WS-DATE2-DAY                          
                                                                                
SMR                MOVE WS-DATE2       TO WS-DATE3                              
                                                                                
      * EVALUA SI PERIODO DE LIQUIDACION DE COMISIONES POR USO DE CAJAS         
      * DE SEGURIDAD ES MENSUAL, TRIMESTRAL, SEMESTRAL, ANUAL O NO HAY          
      * PERIODO CON VALORES DE SYSIN: 1,2,3,4,0 RESPECTIVAMENTE                 
                                                                                
                   EVALUATE WS-SYSIN                                            
                                                                                
                      WHEN 0                                                    
                                                                                
                        MOVE ZEROS TO LI-IMPORTE                                
                                      LIS-IMPORTE-LIQ                           
                                      IMP-IMPORTE                               
                                                                                
      *                 MOVE SPACES TO IMP-FEC-DEB                              
                        MOVE ZEROS  TO LI-FECHA                                 
      *                                IMP-FEC-DEB                              
                                                                                
                      WHEN 1                                                    
                                                                                
      * CALCULA IMPORTE A DEBITAR SEGUN COMISION Y PORCENTAJE DE                
      * BONIFICACION DEL CLIENTE                                                
      * IDEM EN TODOS LOS WHEN                                                  
                                                                                
                        COMPUTE LI-IMPORTE = 1 * (OB-CS-COMI *                  
                          ( 1 - ( AL-CS-POR-BONIF-COMI / 100)))                 
                        DISPLAY AL-CS-POR-BONIF-COMI                            
                        MOVE LI-IMPORTE TO LIS-IMPORTE-LIQ                      
                                           IMP-IMPORTE                          
                                                                                
      * CALCULA LA FECHA DE DEBITO DEL IMPORTE SEGUN PERIODO DE                 
      * LIQUIDACION DE COMISION: A 30,90,180,360 DIAS RESPECTIVAMENTE           
      * IDEM EN TODOS LOS WHEN                                                  
                                                                                
                                                                                
                         COMPUTE LI-FECHA =                                     
                       FUNCTION DATE-OF-INTEGER(                                
                        FUNCTION INTEGER-OF-DATE(WS-DATE3) + 30 )               
                                                                                
                      WHEN 2                                                    
                                                                                
                        COMPUTE LI-IMPORTE = 3 * ( OB-CS-COMI *                 
                          ( 1 - (  AL-CS-POR-BONIF-COMI / 100)))                
                                                                                
                        MOVE LI-IMPORTE TO LIS-IMPORTE-LIQ                      
                                           IMP-IMPORTE                          
                                                                                
                       COMPUTE  LI-FECHA =                                      
                        FUNCTION DATE-OF-INTEGER(                               
                        FUNCTION INTEGER-OF-DATE(WS-DATE3) + 90 )               
                                                                                
                    WHEN 3                                                      
                                                                                
                        COMPUTE LI-IMPORTE = 6 * ( OB-CS-COMI *                 
                         ( 1 - (AL-CS-POR-BONIF-COMI / 100)))                   
                                                                                
                        MOVE LI-IMPORTE TO LIS-IMPORTE-LIQ                      
                                           IMP-IMPORTE                          
                                                                                
                      COMPUTE LI-FECHA =                                        
                        FUNCTION DATE-OF-INTEGER (                              
                       FUNCTION INTEGER-OF-DATE (WS-DATE3) + 180 )              
                                                                                
                    WHEN 4                                                      
                                                                                
                        COMPUTE LI-IMPORTE = 12 * ( OB-CS-COMI *                
                         (1 - (AL-CS-POR-BONIF-COMI / 100)))                    
                                                                                
                        MOVE LI-IMPORTE TO LIS-IMPORTE-LIQ                      
                                           IMP-IMPORTE                          
                                                                                
                      COMPUTE LI-FECHA =                                        
                        FUNCTION DATE-OF-INTEGER(                               
                        FUNCTION INTEGER-OF-DATE(WS-DATE3) + 360 )              
                                                                                
                    WHEN OTHER                                                  
                                                                                
                        DISPLAY 'PERIODO INVALIDO DE LIQUIDACION DE '           
                                  'COMISION POR CAJA DE SEGURIDAD'              
                                                                                
                END-EVALUATE                                                    
                                                                                
      * MUEVE CAMPOS A LOS CAMPOS DE LOS ARCHIVOS E IMPRESION                   
                                                                                
                MOVE LI-FECHA       TO WS-DATE                                  
                MOVE LI-FECHA       TO LIS-FECHA-LIQ                            
                MOVE WS-DATE-DAY    TO IMP-DEB-DAY                              
                MOVE WS-DATE-MONTH  TO IMP-DEB-MONTH                            
                MOVE WS-DATE-YEAR   TO IMP-DEB-YEAR                             
                                                                                
                MOVE AL-CS-NRO-CUENTA TO LI-NRO-CTA                             
                                      LIS-NROCTA-LIQ                            
                                      IMP-NROCTA                                
                                                                                
                MOVE WS-CODE-DEB TO LI-NRO-COD                                  
                                    LIS-NROCOD-LIQ                              
                                    IMP-NROCOD                                  
                                                                                
                MOVE AL-CS-POR-BONIF-COMI TO IMP-BONIF.                         
                                                                                
       2300F-SEARCH-TYPE. EXIT.                                                 
                                                                                
                                                                                
      * IMPRIME EL LISTADO DE LIQUIDACIONES DE COMISIONES                       
                                                                                
       6250I-PRINT-DETAIL.                                                      
                                                                                
           IF WS-COUNT-LINE GREATER THAN 64 THEN                                
                                                                                
              PERFORM 6500I-PRINT-TITLE THRU                                    
                      6500F-PRINT-TITLE                                         
                                                                                
           END-IF.                                                              
                                                                                
           WRITE REG-IMPRE FROM WS-FILLED-BLANK AFTER 1                         
                                                                                
           IF WS-FS-IMPRE IS NOT EQUAL "00"                                     
              DISPLAY "ERROR EN WRITE LISTADO: "  WS-FS-IMPRE                   
              SET WS-EOF TO TRUE                                                
                                                                                
           END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-LINE.                                              
                                                                                
           WRITE REG-IMPRE FROM IMP-DETAIL AFTER 1                              
           IF WS-FS-IMPRE IS NOT EQUAL "00"                                     
              DISPLAY "ERROR EN WRITE LISTADO: "  WS-FS-IMPRE                   
              SET WS-EOF TO TRUE                                                
                                                                                
           END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-LINE.                                              
                                                                                
       6250F-PRINT-DETAIL. EXIT.                                                
                                                                                
                                                                                
      * IMPRIME LOS TITULOS Y CABECERAS DEL LISTADO                             
                                                                                
       6500I-PRINT-TITLE.                                                       
SMR   *    COPY TITIMP4.                                                        
           MOVE 5 TO WS-COUNT-LINE.                                             
           MOVE WS-COUNT-PAGE TO WS-NRO-PAGE                                    
                                                                                
                                                                                
                                                                                
           IF WS-FS-IMPRE IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN WRITE IMPRESION = ' WS-FS-IMPRE                 
              SET WS-EOF TO TRUE                                                
           ELSE                                                                 
              WRITE REG-IMPRE FROM WS-FILLED AFTER PAGE                         
           END-IF.                                                              
                                                                                
                                                                                
           IF WS-FS-IMPRE IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN WRITE IMPRESION = ' WS-FS-IMPRE                 
              SET WS-EOF TO TRUE                                                
           ELSE                                                                 
              WRITE REG-IMPRE FROM WS-TITLE-CENTRAL AFTER 1                     
                                                                                
           END-IF.                                                              
                                                                                
                                                                                
           IF WS-FS-IMPRE IS NOT EQUAL TO '00'                                  
             DISPLAY 'ERROR EN WRITE IMPRESION = ' WS-FS-IMPRE                  
              SET WS-EOF TO TRUE                                                
           ELSE                                                                 
              WRITE REG-IMPRE FROM WS-TITLE-SECOND AFTER 1                      
           END-IF.                                                              
                                                                                
                                                                                
           IF WS-FS-IMPRE IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN WRITE IMPRESION = ' WS-FS-IMPRE                 
              SET WS-EOF TO TRUE                                                
           ELSE                                                                 
              WRITE REG-IMPRE FROM WS-FILLED AFTER 1                            
           END-IF.                                                              
                                                                                
                                                                                
           IF WS-FS-IMPRE IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN WRITE IMPRESION = ' WS-FS-IMPRE                 
              SET WS-EOF TO TRUE                                                
           ELSE                                                                 
              WRITE REG-IMPRE FROM IMP-SUBTITLE AFTER 1                         
           END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-PAGE.                                              
       6500F-PRINT-TITLE. EXIT.                                                 
                                                                                
                                                                                
      * GRABA LA INFORMACION EN LOS ARCHIVOS MAESTROS                           
      * LIQUIDACION Y LISTADO LIQUIDACION                                       
                                                                                
       7200I-WRITE-MASTER.                                                      
                                                                                
            WRITE REG-LIQUI FROM REG-LIQUIDACION                                
                                                                                
            EVALUATE WS-FS-LIQUI                                                
                                                                                
               WHEN 00                                                          
                                                                                
                   CONTINUE                                                     
                                                                                
                WHEN OTHER                                                      
                    DISPLAY 'ERR GRABAR LIQUIDACION' WS-FS-LIQUI                
                                                                                
            END-EVALUATE.                                                       
                                                                                
            WRITE REG-LISTA FROM REG-LIS-LIQ                                    
                                                                                
            EVALUATE WS-FS-LISTA                                                
                                                                                
               WHEN 00                                                          
                                                                                
                   CONTINUE                                                     
                                                                                
                WHEN OTHER                                                      
                    DISPLAY 'ERR GRABAR LIQUIDACION' WS-FS-LISTA                
                                                                                
            END-EVALUATE.                                                       
                                                                                
       7200F-WRITE-MASTER. EXIT.                                                
                                                                                
                                                                                
       9999I-END.                                                               
SMR   * NO SE CIERRAN LOS ARCHIVOS REEMPLAZADOS POR TABLAS DB2                  
      * CIERRE DE LOS ARCHIVOS DEL PROGRAMA                                     
                                                                                
SMR   *     CLOSE DESCRIPCION.                                                  
                                                                                
SMR   *     IF WS-FS-DESCRIP IS NOT EQUAL '00'                                  
SMR   *        DISPLAY 'ERROR EN CLOSE DESCRIPCION = ' WS-FS-DESCRIP            
SMR   *        MOVE 9999 TO RETURN-CODE                                         
SMR   *        SET WS-EOF TO TRUE                                               
SMR   *     END-IF.                                                             
                                                                                
                                                                                
SMR   *     CLOSE CAJA.                                                         
                                                                                
SMR   *     IF WS-FS-BOX IS NOT EQUAL '00'                                      
SMR   *        DISPLAY 'ERROR EN CLOSE CAJAS = ' WS-FS-BOX                      
SMR   *        MOVE 9999 TO RETURN-CODE                                         
SMR   *        SET WS-EOF TO TRUE                                               
SMR   *     END-IF.                                                             
                                                                                
                                                                                
SMR   *     CLOSE CLIENTE.                                                      
                                                                                
SMR   *     IF WS-FS-CLI IS NOT EQUAL '00'                                      
SMR   *        DISPLAY 'ERROR EN CLOSE PERSONA = ' WS-FS-CLI                    
SMR   *        MOVE 9999 TO RETURN-CODE                                         
SMR   *        SET WS-EOF TO TRUE                                               
SMR   *     END-IF.                                                             
                                                                                
                                                                                
SMR   *     CLOSE RELACION.                                                     
                                                                                
SMR   *     IF WS-FS-RELA IS NOT EQUAL '00'                                     
SMR   *        DISPLAY 'ERROR EN CLOSE RELACION = ' WS-FS-RELA                  
SMR   *        MOVE 9999 TO RETURN-CODE                                         
SMR   *        SET WS-EOF TO TRUE                                               
SMR   *     END-IF.                                                             
                                                                                
                                                                                
            CLOSE LIQUIDACION.                                                  
                                                                                
            IF WS-FS-LIQUI IS NOT EQUAL '00'                                    
               DISPLAY 'ERROR EN CLOSE LIQUIDACION = ' WS-FS-LIQUI              
               MOVE 9999 TO RETURN-CODE                                         
               SET WS-EOF TO TRUE                                               
            END-IF.                                                             
                                                                                
                                                                                
            CLOSE LISTADO.                                                      
                                                                                
            IF WS-FS-LISTA IS NOT EQUAL '00'                                    
               DISPLAY 'ERROR EN CLOSE LISTADO = ' WS-FS-LISTA                  
               MOVE 9999 TO RETURN-CODE                                         
               SET WS-EOF TO TRUE                                               
            END-IF.                                                             
                                                                                
                                                                                
            CLOSE IMPRESION.                                                    
                                                                                
            IF WS-FS-IMPRE IS NOT EQUAL '00'                                    
               DISPLAY 'ERROR EN CLOSE IMPRESION = ' WS-FS-IMPRE                
               MOVE 9999 TO RETURN-CODE                                         
               SET WS-EOF TO TRUE                                               
            END-IF.                                                             
                                                                                
       9999F-END. EXIT.                                                         

