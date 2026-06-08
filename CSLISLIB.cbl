       IDENTIFICATION DIVISION.                                                 
SMR    PROGRAM-ID CSLISLIB.                                                     
       AUTHOR. SMRKRALJEVIC.                                                    
                                                                                
      ******************************************************************        
      *  SISTEMA DE CAJAS DE SEGURIDAD                                 *        
      *                                                                *        
      *  LISTADO CAJA SEGURIDAD                                        *        
      *  POR TIPO Y DISPONIBILIDAD LIBRE                               *        
      *                                                                *        
      ******************************************************************        
SMR   *  FECHA:  **   12/12/2023                                       *        
      ******************************************************************        
                                                                                
       ENVIRONMENT DIVISION.                                                    
       CONFIGURATION SECTION.                                                   
                                                                                
       SPECIAL-NAMES.                                                           
           DECIMAL-POINT IS COMMA.                                              
                                                                                
       INPUT-OUTPUT SECTION.                                                    
                                                                                
       FILE-CONTROL.                                                            
SMR   * SE QUITA LA COPY DEL ARCHIVO, NO ES NECESARIA PORQUE EL                 
SMR   * ARCHIVO ALU0054.CAJAS.KSDS.VSAM SE REEMPLAZA POR TABLA DB2              
SMR   * ALU0054.CSMAES                                                          
                                                                                
SMR   *COPY CFSELCAJ.                                                           
                                                                                
SMR   * NO ES NECESARIA LA SELECT DEL ARCHIVO DADO QUE NO SE ACCEDE             
SMR   * AL MISMO SE REEMPLAZA POR TABLA DB2 CSOBSERV                            
                                                                                
             SELECT LISTADO ASSIGN DDLISTA                                      
             FILE STATUS  IS WS-FS-LISTA.                                       
                                                                                
                                                                                
       DATA DIVISION.                                                           
       FILE SECTION.                                                            
                                                                                
SMR   * NO ES NECESARIA LA FD DEL ARCHIVO DADO QUE NO SE ACCEDE AL MISMO        
SMR   *FD CAJA.                                                                 
SMR   *COPY CFDFCAJ.                                                            
                                                                                
       FD LISTADO                                                               
            BLOCK CONTAINS 0 RECORDS                                            
            RECORDING MODE IS F.                                                
                                                                                
       01 REG-LISTA  PIC X(132).                                                
                                                                                
      ******************************************************************        
       WORKING-STORAGE SECTION.                                                 
      ******************************************************************        
                                                                                
       01  WS-INICIO     PIC X(30) VALUE 'INICIO WORKING STORAGE'.              
                                                                                
      *********** FILE STATUS ***********                                       
                                                                                
       77  WS-FS-LISTA             PIC XX          VALUE SPACES.                
                                                                                
SMR   * NO SE CONTROLA EL FILE STATUS PORQUE NO SE ACCEDE A ARCHIVOS            
                                                                                
SMR   *77  WS-FS-BOX               PIC XX          VALUE SPACES.                
SMR   *77  WS-FS-DESCRIP           PIC XX          VALUE SPACES.                
                                                                                
      *********** CONTADOR PAGINAS Y LINEAS ***********                         
                                                                                
       77 WS-COUNT-LINE           PIC 99             VALUE 68.                  
       77 WS-COUNT-PAGE           PIC 99             VALUE 01.                  
                                                                                
SMR   * VARIABLE PARA CONTROLAR SQLCODE                                         
                                                                                
SMR    77 WS-SQLCODE    PIC +++999 USAGE DISPLAY VALUE ZEROS.                   
                                                                                
      *********** FIN LECTURA ***********                                       
                                                                                
       01  WS-END-READ            PIC X.                                        
           88 WS-EOF                        VALUE 'Y'.                          
           88 WS-NOT-EOF                    VALUE 'N'.                          
                                                                                
      *********** FECHA ACEPTADA ********                                       
                                                                                
       01 WS-DATE-ACCEPT.                                                       
          03 WS-ACC-YEAR               PIC 9(2).                                
          03 WS-ACC-MONTH              PIC 9(2).                                
          03 WS-ACC-DAY                PIC 9(2).                                
                                                                                
       01 WS-CENTURY.                                                           
          03 WS-CENT               PIC 9(2)       VALUE 20.                     
          03 WS-CENT-YEAR          PIC 9(2).                                    
                                                                                
       01 WS-DATE.                                                              
          03 WS-DATE-YEAR      PIC 9999           VALUE ZEROS.                  
          03 WS-DATE-MONTH     PIC 99             VALUE ZEROS.                  
          03 WS-DATE-DAY       PIC 99             VALUE ZEROS.                  
                                                                                
       01 WS-FILLED-BLANK        PIC X(133)         VALUE ALL ' '.              
                                                                                
                                                                                
       01  WS-FIN         PIC X(30) VALUE 'FINAL WORKING STORAGE'.              
                                                                                
SMR   *****************************************************************         
SMR   * INCLUDE AREA COMUNICACIONES SQL                                         
SMR   *****************************************************************         
SMR             EXEC SQL                                                        
                                                                                
SMR               INCLUDE SQLCA                                                 
                                                                                
SMR             END-EXEC.                                                       
                                                                                
      *****************************************************************         
SMR   * INCLUDE TABLA DB2 CSMAES  (DCLGEN)                                      
      *****************************************************************         
SMR             EXEC SQL                                                        
                                                                                
SMR               INCLUDE CSMAES                                                
                                                                                
SMR             END-EXEC.                                                       
                                                                                
      *****************************************************************         
SMR   * INCLUDE TABLA DB2 CSOBSERV (DCLGEN)                                     
      *****************************************************************         
SMR             EXEC SQL                                                        
                                                                                
SMR               INCLUDE CSOBSERV                                              
                                                                                
SMR             END-EXEC.                                                       
                                                                                
SMR             EXEC SQL                                                        
SMR               DECLARE CURBOX CURSOR                                         
SMR               FOR                                                           
SMR               SELECT CS_NRO_CAJA,                                           
SMR                      CS_TIP_CAJA,                                           
SMR                      CS_MARCA_ACTIVA,                                       
SMR                      CS_ID_LLAVE                                            
SMR               FROM ALU0054.CSMAES                                           
SMR               WHERE CS_MARCA_ACTIVA = 'L'                                   
SMR               ORDER BY CS_TIP_CAJA                                          
SMR             END-EXEC.                                                       
      ******************************************************************        
      *                                                                *        
      * LAYOUT ARCHIVOS                                                *        
      *                                                                *        
      ******************************************************************        
SMR   * LA COPY NO SON NECESARIAS DADO QUE NO SE ACCEDE A LOS ARCHIVOS          
SMR   *COPY CSCAJA.                                                             
                                                                                
       01 WS-FILLED             PIC X(132) VALUE ALL '*'.                       
                                                                                
       01 WS-TITLE-CENTRAL.                                                     
          03 FILLER             PIC X(02)  VALUE '* '.                          
          03 WS-NAME-PGM        PIC X(12)  VALUE 'PGMXXXXX'.                    
          03 FILLER             PIC X(32)  VALUE SPACES.                        
          03 WS-NAME-LIS        PIC X(50)  VALUE SPACES.                        
          03 FILLER             PIC X(24)  VALUE SPACES.                        
          03 WS-TIT-DATE.                                                       
             05 WS-DAY          PIC 9(02)  VALUE ZEROS.                         
             05 FILLER          PIC X      VALUE '-'.                           
             05 WS-MONTH        PIC 9(02)  VALUE ZEROS.                         
             05 FILLER          PIC X      VALUE '-'.                           
             05 WS-YEAR         PIC 9(04)  VALUE ZEROS.                         
          03 FILLER             PIC X(02)  VALUE ' *'.                          
                                                                                
       01 WS-TITLE-SECOND.                                                      
          03 FILLER             PIC X(118) VALUE '*'.                           
          03 FILLER             PIC X(10)  VALUE 'PAGINA N° '.                  
          03 WS-NRO-PAGE        PIC 9(02)  VALUE ZEROS.                         
          03 FILLER             PIC X(02)  VALUE ' *'.                          
                                                                                
      ******************************************************************        
      *                                                                *        
      * LAYOUT LISTADO DE CAJA DE SEGURIDAD                            *        
      *                                                                *        
      ******************************************************************        
                                                                                
       01 IMP-SUBTITLE.                                                         
          03 FILLER          PIC X(12) VALUE '  IDCAJA    '.                    
          03 FILLER          PIC X(09) VALUE 'TIPO     '.                       
          03 FILLER          PIC X(16) VALUE 'DISPONIBILIDAD  '.                
          03 FILLER          PIC X(09) VALUE 'IDLLAVE  '.                       
                                                                                
                                                                                
       01 IMP-LINE.                                                             
          03 IMP-LIN-ONE     PIC X(22) VALUE ALL '-'.                           
          03 IMP-LI-TWO      PIC X(02) VALUE '><'.                              
          03 IMP-LI-THREE    PIC X(22) VALUE ALL '-'.                           
                                                                                
                                                                                
       01 IMP-DETAIL.                                                           
          03 SEP00               PIC X(03)     VALUE SPACES.                    
          03 IMP-IDBOX           PIC ZZ9       VALUE ZEROS.                     
          03 SEP01               PIC X(06)     VALUE SPACES.                    
          03 IMP-TYPEBOX         PIC X(06)     VALUE ZEROS.                     
          03 SEP02               PIC X(08)     VALUE SPACES.                    
          03 IMP-MARK            PIC X(05)     VALUE SPACES.                    
          03 SEP03               PIC X(07)     VALUE SPACES.                    
          03 IMP-IDKEY           PIC Z(04)9    VALUE ZEROS.                     
                                                                                
      ******************************************************************        
                                                                                
       PROCEDURE DIVISION.                                                      
                                                                                
      ******************************************************************        
      *                                                                *        
      *      CUERPO PRINCIPAL DEL PROGRAMA                             *        
      *                                                                *        
      ******************************************************************        
                                                                                
       MAIN-PROGRAM-BEGIN.                                                      
                                                                                
           PERFORM 1000I-BEGIN THRU 1000F-BEGIN.                                
                                                                                
           PERFORM 2000I-PROCESS THRU 2000F-PROCESS                             
                                 UNTIL WS-EOF.                                  
                                                                                
           PERFORM 9999I-END THRU 9999F-END.                                    
                                                                                
       MAIN-PROGRAM-END. GOBACK.                                                
                                                                                
                                                                                
       1000I-BEGIN.                                                             
                                                                                
           ACCEPT WS-DATE-ACCEPT FROM DATE.                                     
                                                                                
           MOVE WS-ACC-YEAR    TO WS-CENT-YEAR.                                 
           MOVE WS-ACC-DAY     TO WS-DAY.                                       
           MOVE WS-ACC-MONTH   TO WS-MONTH.                                     
           MOVE WS-CENTURY     TO WS-YEAR.                                      
                                                                                
           SET WS-NOT-EOF TO TRUE.                                              
                                                                                
SMR   * NO SE NECESITA ABRIR ARCHIVO PORQUE NO SE ACCEDE AL MISMO               
SMR   * ES REEMPLAZADO POR LA TABLA DB2 CSMAES                                  
                                                                                
SMR   *    OPEN INPUT CAJA.                                                     
                                                                                
SMR   *    IF WS-FS-BOX NOT EQUAL '00'                                          
SMR   *       DISPLAY 'ERROR EN OPEN CAJAS = ' WS-FS-BOX                        
SMR   *       MOVE 9999 TO RETURN-CODE                                          
SMR   *       SET WS-EOF TO TRUE                                                
SMR   *    END-IF.                                                              
                                                                                
SMR   ******************************************************************        
SMR   *                                                                *        
SMR   * APERTURA DEL CURSOR DE CSMAES                                  *        
SMR   *                                                                *        
SMR   ******************************************************************        
                                                                                
SMR         EXEC SQL                                                            
SMR            OPEN CURBOX                                                      
SMR         END-EXEC.                                                           
                                                                                
SMR         IF SQLCODE NOT EQUAL ZEROS                                          
SMR            MOVE SQLCODE   TO WS-SQLCODE                                     
SMR            DISPLAY 'ERROR OPEN CURSOR CAJAS     = ' WS-SQLCODE              
SMR         END-IF.                                                             
                                                                                
           OPEN OUTPUT LISTADO.                                                 
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL '00'                                     
              DISPLAY 'ERROR EN OPEN LISTADO = ' WS-FS-LISTA                    
              MOVE 9999 TO RETURN-CODE                                          
              SET WS-EOF TO TRUE                                                
            END-IF.                                                             
                                                                                
            MOVE 'LISTADO CAJAS DE SEGURIDAD SIN OCUPAR'                        
                                                                                
                 TO WS-NAME-LIS                                                 
                                                                                
            MOVE 'CSLISLIB' TO WS-NAME-PGM                                      
                                                                                
            PERFORM 2500I-PRINT-TITLE THRU                                      
                    2500F-PRINT-TITLE.                                          
                                                                                
       1000F-BEGIN. EXIT.                                                       
                                                                                
                                                                                
       2000I-PROCESS.                                                           
                                                                                
SMR   * COMO EL ARCHIVO NO SE ACCEDE NO SE LEE                                  
SMR   *     READ CAJA INTO CS-CAJA                                              
                                                                                
SMR   *         EVALUATE WS-FS-BOX                                              
                                                                                
SMR   *           WHEN '00'                                                     
                                                                                
SMR   *              PERFORM 2100I-MOVE-DETAIL THRU                             
SMR   *                      2100F-MOVE-DETAIL                                  
                                                                                
SMR   *              PERFORM 2200I-PRINT-DETAIL THRU                            
SMR   *                      2200F-PRINT-DETAIL                                 
                                                                                
SMR   *           WHEN '10'                                                     
                                                                                
SMR   *              DISPLAY 'FIN DE ARCHIVO'                                   
SMR   *              SET WS-EOF TO TRUE                                         
                                                                                
SMR   *           WHEN OTHER                                                    
                                                                                
SMR   *              DISPLAY "* ERROR EN READ ENTRADA = " WS-FS-BOX             
SMR   *              MOVE 9999 TO RETURN-CODE                                   
SMR   *              SET WS-EOF TO TRUE                                         
                                                                                
SMR   *         END-EVALUATE.                                                   
                                                                                
SMR   * SE HACE FETCH PARA RECUPERAR FILAS DE CSMAES                            
SMR         EXEC SQL                                                            
                                                                                
SMR           FETCH CURBOX                                                      
SMR           INTO :MA-CS-NRO-CAJA,                                             
SMR                :MA-CS-TIP-CAJA,                                             
SMR                :MA-CS-MARCA-ACTIVA,                                         
SMR                :MA-CS-ID-LLAVE                                              
SMR            END-EXEC.                                                        
                                                                                
SMR                EVALUATE SQLCODE                                             
                                                                                
SMR                  WHEN ZEROS                                                 
                                                                                
SMR                  PERFORM 2100I-MOVE-DETAIL THRU                             
SMR                          2100F-MOVE-DETAIL                                  
                                                                                
SMR                  PERFORM 2200I-PRINT-DETAIL THRU                            
SMR                          2200F-PRINT-DETAIL                                 
                                                                                
SMR               WHEN +100                                                     
                                                                                
SMR                 DISPLAY 'FIN DE ARCHIVO'                                    
SMR                  SET WS-EOF TO TRUE                                         
                                                                                
SMR               WHEN OTHER                                                    
SMR                  MOVE SQLCODE TO WS-SQLCODE                                 
SMR                  DISPLAY "* ERROR EN FETCH CURBOX = " WS-SQLCODE            
SMR                  MOVE 9999 TO RETURN-CODE                                   
SMR                  SET WS-EOF TO TRUE                                         
                                                                                
SMR             END-EVALUATE.                                                   
                                                                                
       2000F-PROCESS. EXIT.                                                     
                                                                                
                                                                                
       2100I-MOVE-DETAIL.                                                       
                                                                                
           MOVE MA-CS-NRO-CAJA TO IMP-IDBOX                                     
                                                                                
           EVALUATE MA-CS-TIP-CAJA                                              
                                                                                
           WHEN 'SMA'                                                           
                                                                                
             MOVE 'SMALL' TO IMP-TYPEBOX                                        
                                                                                
           WHEN 'MED'                                                           
                                                                                
             MOVE 'MEDIUM' TO IMP-TYPEBOX                                       
                                                                                
           WHEN 'LAR'                                                           
                                                                                
             MOVE 'LARGE' TO IMP-TYPEBOX                                        
                                                                                
           WHEN 'HIP'                                                           
                                                                                
             MOVE 'HIPER' TO IMP-TYPEBOX                                        
                                                                                
           END-EVALUATE.                                                        
                                                                                
                                                                                
             MOVE 'LIBRE' TO IMP-MARK                                           
                                                                                
             MOVE MA-CS-ID-LLAVE     TO IMP-IDKEY .                             
                                                                                
       2100F-MOVE-DETAIL. EXIT.                                                 
                                                                                
                                                                                
       2200I-PRINT-DETAIL.                                                      
                                                                                
           IF WS-COUNT-LINE GREATER THAN 65 THEN                                
              PERFORM 2500I-PRINT-TITLE THRU                                    
                      2500F-PRINT-TITLE                                         
           END-IF.                                                              
                                                                                
           WRITE REG-LISTA FROM WS-FILLED-BLANK AFTER 1                         
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LISTA                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-LINE.                                              
                                                                                
           IF WS-COUNT-LINE GREATER THAN 65 THEN                                
              PERFORM 2500I-PRINT-TITLE THRU                                    
                      2500F-PRINT-TITLE                                         
           END-IF.                                                              
                                                                                
           WRITE REG-LISTA FROM IMP-DETAIL AFTER 1                              
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LISTA                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-LINE.                                              
                                                                                
           IF WS-COUNT-LINE GREATER THAN 65 THEN                                
              PERFORM 2500I-PRINT-TITLE THRU                                    
                      2500F-PRINT-TITLE                                         
           END-IF.                                                              
                                                                                
       2200F-PRINT-DETAIL. EXIT.                                                
                                                                                
                                                                                
                                                                                
       2500I-PRINT-TITLE.                                                       
                                                                                
           MOVE 5 TO WS-COUNT-LINE.                                             
           MOVE WS-COUNT-PAGE TO WS-NRO-PAGE                                    
                                                                                
                                                                                
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA                   
              SET WS-EOF TO TRUE                                                
           ELSE                                                                 
              WRITE REG-LISTA FROM WS-FILLED AFTER PAGE                         
           END-IF.                                                              
                                                                                
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA                   
              SET WS-EOF TO TRUE                                                
           ELSE                                                                 
              WRITE REG-LISTA FROM WS-TITLE-CENTRAL AFTER 1                     
                                                                                
           END-IF.                                                              
                                                                                
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                                  
             DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA                    
              SET WS-EOF TO TRUE                                                
           ELSE                                                                 
              WRITE REG-LISTA FROM WS-TITLE-SECOND AFTER 1                      
           END-IF.                                                              
                                                                                
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA                   
              SET WS-EOF TO TRUE                                                
           ELSE                                                                 
              WRITE REG-LISTA FROM WS-FILLED AFTER 1                            
           END-IF.                                                              
                                                                                
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN WRITE LISTADO = ' WS-FS-LISTA                   
              SET WS-EOF TO TRUE                                                
           ELSE                                                                 
              WRITE REG-LISTA FROM IMP-SUBTITLE AFTER 1                         
           END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-PAGE.                                              
                                                                                
       2500F-PRINT-TITLE. EXIT.                                                 
                                                                                
                                                                                
                                                                                
       9999I-END.                                                               
                                                                                
SMR   * NO NECESITA SERRAR ARCHIVO DADO QUE NO SE ACCEDE AL MISMO               
                                                                                
SMR   *    CLOSE CAJA                                                           
                                                                                
SMR   *    IF WS-FS-BOX NOT EQUAL '00'                                          
SMR   *       DISPLAY 'ERROR EN CLOSE CLIENTE = ' WS-FS-BOX                     
SMR   *       MOVE 9999 TO RETURN-CODE                                          
SMR   *       SET WS-EOF TO TRUE                                                
SMR   *    END-IF.                                                              
                                                                                
                                                                                
           CLOSE LISTADO                                                        
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL '00'                                     
              DISPLAY 'ERROR EN CLOSE LISTADO  = ' WS-FS-LISTA                  
              MOVE 9999 TO RETURN-CODE                                          
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
SMR   * SE CIERRA EL CURSOR DE CSMAES                                           
SMR        EXEC SQL                                                             
SMR          CLOSE CURBOX                                                       
SMR         END-EXEC.                                                           
                                                                                
SMR         IF SQLCODE NOT EQUAL ZEROS                                          
SMR            MOVE SQLCODE TO WS-SQLCODE                                       
SMR            DISPLAY 'ERROR CLOSE CURSOR CAJAS     = ' WS-SQLCODE             
SMR         END-IF.                                                             
                                                                                
       9999F-END. EXIT.                                                         

