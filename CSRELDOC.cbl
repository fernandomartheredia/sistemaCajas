       IDENTIFICATION DIVISION.                                                 
SMR    PROGRAM-ID CSRELDOC.                                                     
       AUTHOR. SMRKRALJEVIC.                                                    
                                                                                
      ******************************************************************        
      *  SISTEMA DE CAJAS DE SEGURIDAD                                 *        
      *                                                                *        
      *  LISTADO RELACION CLIENTE CAJA SEGURIDAD                       *        
      *  ORDENADOS POR TIPO Y NÚMERO DE DOCUMENTO DEL TITULAR          *        
      *  CON SQL EMBEBIDO, ACCESO A TABLA DB2 CSALTER                  *        
      *                                                                *        
      ******************************************************************        
SMR   *  FECHA:  **   23/12/2023                                       *        
      ******************************************************************        
                                                                                
       ENVIRONMENT DIVISION.                                                    
       CONFIGURATION SECTION.                                                   
                                                                                
       SPECIAL-NAMES.                                                           
           DECIMAL-POINT IS COMMA.                                              
                                                                                
       INPUT-OUTPUT SECTION.                                                    
                                                                                
       FILE-CONTROL.                                                            
SMR   *COPY CFSELCLI.                                                           
                                                                                
             SELECT LISTADO ASSIGN DDLISTA                                      
             FILE STATUS  IS WS-FS-LISTA.                                       
                                                                                
SMR   *COPY CFSELREL.                                                           
                                                                                
SMR   * EL ARCHIVO ALU0054.RELACION.KSDS.VSAM SE REEMPLAZA                      
SMR   * LA TABLA DB2 ALU0054.CSALTER                                            
                                                                                
SMR   *      SELECT RELACION ASSIGN DDRELA                                      
SMR   *      FILE STATUS  IS WS-FS-RELA.                                        
                                                                                
       DATA DIVISION.                                                           
       FILE SECTION.                                                            
                                                                                
      *FD CLIENTE.                                                              
      *COPY CFDFCLI.                                                            
                                                                                
      *COPY CFDFREL.                                                            
                                                                                
SMR   *FD RELACION                                                              
SMR   *     BLOCK CONTAINS 0 RECORDS                                            
SMR   *     RECORDING MODE IS F.                                                
                                                                                
SMR   *01 REG-RELA   PIC X(80).                                                 
                                                                                
       FD LISTADO                                                               
            BLOCK CONTAINS 0 RECORDS                                            
            RECORDING MODE IS F.                                                
                                                                                
       01 REG-LISTA  PIC X(132).                                                
                                                                                
      ******************************************************************        
       WORKING-STORAGE SECTION.                                                 
      ******************************************************************        
                                                                                
       01  WS-INICIO     PIC X(30) VALUE 'INICIO WORKING STORAGE'.              
                                                                                
      *********** FILE STATUS ***********                                       
                                                                                
SMR   *77  WS-FS-CLI               PIC XX          VALUE SPACES.                
       77  WS-FS-LISTA             PIC XX          VALUE SPACES.                
SMR   *77  WS-FS-RELA              PIC XX          VALUE SPACES.                
                                                                                
      *********** CONTADOR PAGINAS Y LINEAS ***********                         
                                                                                
       77 WS-COUNT-LINE           PIC 99             VALUE 68.                  
       77 WS-COUNT-PAGE           PIC 99             VALUE 01.                  
                                                                                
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
                                                                                
       01 WS-LIS-DATE.                                                          
          03 WS-LIS-DATE-DAY       PIC 99             VALUE ZEROS.              
          03 FILLER                PIC X              VALUE '-'.                
          03 WS-LIS-DATE-MONTH     PIC 99             VALUE ZEROS.              
          03 FILLER                PIC X              VALUE '-'.                
          03 WS-LIS-DATE-YEAR      PIC 9999           VALUE ZEROS.              
                                                                                
       01 WS-COPY-DATE.                                                         
          03 WS-COPY-DATE-YEAR     PIC 9999           VALUE ZEROS.              
          03 FILLER                PIC X              VALUE '-'.                
          03 WS-COPY-DATE-MONTH    PIC 99             VALUE ZEROS.              
          03 FILLER                PIC X              VALUE '-'.                
          03 WS-COPY-DATE-DAY      PIC 99             VALUE ZEROS.              
       01 WS-FILLED-BLANK        PIC X(133)         VALUE ALL ' '.              
                                                                                
                                                                                
       01  WS-FIN         PIC X(30) VALUE 'FINAL WORKING STORAGE'.              
                                                                                
      ********************* AREA SQL ***********************************        
                                                                                
SMR    77  WS-SQLCODE    PIC +++999 USAGE DISPLAY VALUE ZEROS.                  
SMR    77  NOT-FOUND     PIC S9(9) COMP VALUE  +100.                            
                                                                                
SMR          EXEC SQL                                                           
SMR             INCLUDE SQLCA                                                   
SMR          END-EXEC.                                                          
                                                                                
SMR          EXEC SQL                                                           
SMR             INCLUDE CSALTER                                                 
SMR          END-EXEC.                                                          
                                                                                
SMR          EXEC SQL                                                           
SMR             DECLARE CUR-RELA CURSOR                                         
SMR             FOR                                                             
SMR             SELECT CS_TIP_DOC,                                              
SMR                    CS_NRO_DOC,                                              
SMR                    CS_NRO_CAJA,                                             
SMR                    CS_TIP_CUENTA,                                           
SMR                    CS_NRO_CUENTA,                                           
SMR                    CS_TIP_DOC_AUT,                                          
SMR                    CS_NRO_DOC_AUT,                                          
SMR                    CS_POR_BONIF_COMI,                                       
SMR                    CS_FEC_ALTA                                              
SMR             FROM ALU0054.CSALTER                                            
SMR             ORDER BY CS_TIP_DOC, CS_NRO_DOC ASC                             
SMR          END-EXEC.                                                          
                                                                                
      ******************************************************************        
      *                                                                *        
      * LAYOUT LISTADO DE RELACION CLIENTE/CAJA DE SEGURIDAD           *        
      *                                                                *        
      ******************************************************************        
SMR   *COPY CSRELAC.                                                            
SMR   *COPY TITULO.                                                             
                                                                                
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
SMR    01 IMP-SUBTITLE.                                                         
SMR       03 FILLER          PIC X(13) VALUE '  TIPDOC     '.                   
SMR       03 FILLER          PIC X(11) VALUE 'NRODOC     '.                     
SMR       03 FILLER          PIC X(08) VALUE 'IDCJA   '.                        
SMR       03 FILLER          PIC X(09) VALUE 'NROCTA   '.                       
SMR       03 FILLER          PIC X(13) VALUE 'TIPDOC-AUT   '.                   
SMR       03 FILLER          PIC X(14) VALUE 'NRODOC-AUT    '.                  
SMR       03 FILLER          PIC X(07) VALUE 'BONIF  '.                         
SMR       03 FILLER          PIC X(12) VALUE 'FECHA ALTA  '.                    
                                                                                
                                                                                
SMR    01 IMP-LINE.                                                             
SMR       03 IMP-LIN-ONE     PIC X(36) VALUE ALL '-'.                           
SMR       03 IMP-LI-TWO      PIC X(02) VALUE '><'.                              
SMR       03 IMP-LI-THREE    PIC X(38) VALUE ALL '-'.                           
                                                                                
                                                                                
SMR    01 IMP-DETAIL.                                                           
SMR       03 SEP00               PIC X(04)     VALUE '    '.                    
SMR       03 IMP-TIPDOC          PIC X(02)     VALUE SPACES.                    
SMR       03 SEP01               PIC X(04)     VALUE '    '.                    
SMR       03 IMP-NRODOC          PIC 9(11)     VALUE ZEROS.                     
SMR       03 SEP02               PIC X(04)     VALUE '    '.                    
SMR       03 IMP-NROBOX          PIC 9(03)     VALUE ZEROS.                     
SMR       03 SEP04               PIC X(05)     VALUE '     '.                   
SMR       03 IMP-NROCTA          PIC 9(05)     VALUE ZEROS.                     
SMR       03 SEP06               PIC X(06)     VALUE '      '.                  
SMR       03 IMP-TIPAUT          PIC 9(02)     VALUE ZEROS.                     
SMR       03 SEP07               PIC X(08)     VALUE '        '.                
SMR       03 IMP-NROAUT          PIC 9(11)     VALUE ZEROS.                     
SMR       03 SEP03               PIC X(04)       VALUE '    '.                  
SMR       03 IMP-BONIF           PIC 9(03)     VALUE ZEROS.                     
SMR       03 SEP08               PIC X(03)     VALUE '   '.                     
SMR       03 IMP-FEC-ALTA.                                                      
SMR          05 IMP-ALTA-DAY     PIC 9(02)     VALUE ZEROS.                     
SMR          05 SEP010           PIC X         VALUE '-'.                       
SMR          05 IMP-ALTA-MONTH   PIC 9(02)     VALUE ZEROS.                     
SMR          05 SEP11            PIC X         VALUE '-'.                       
SMR          05 IMP-ALTA-YEAR    PIC 9(04)     VALUE ZEROS.                     
                                                                                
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
                                                                                
                                                                                
SMR   *    OPEN INPUT CLIENTE.                                                  
                                                                                
SMR   *    IF WS-FS-CLI NOT EQUAL '00'                                          
SMR   *       DISPLAY 'ERROR EN OPEN CLIENTE = ' WS-FS-CLI                      
SMR   *       MOVE 9999 TO RETURN-CODE                                          
SMR   *       SET WS-EOF TO TRUE                                                
SMR   *    END-IF.                                                              
                                                                                
                                                                                
SMR   *    OPEN INPUT RELACION.                                                 
                                                                                
SMR   *    IF WS-FS-RELA IS NOT EQUAL '00'                                      
SMR   *       DISPLAY 'ERROR EN OPEN RELACION = ' WS-FS-RELA                    
SMR   *       MOVE 9999 TO RETURN-CODE                                          
SMR   *       SET WS-EOF TO TRUE                                                
SMR   *    END-IF.                                                              
                                                                                
                                                                                
           OPEN OUTPUT LISTADO.                                                 
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL '00'                                     
              DISPLAY 'ERROR EN OPEN LISTADO = ' WS-FS-LISTA                    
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
                                                                                
SMR        IF SQLCODE NOT EQUAL ZEROS                                           
SMR           MOVE SQLCODE   TO WS-SQLCODE                                      
SMR           DISPLAY 'ERROR OPEN CURSOR RELACION     = ' WS-SQLCODE            
SMR        END-IF.                                                              
                                                                                
           MOVE 'LISTADO RELACION POR TIPO Y NRO DOC TITULAR'                   
                                                                                
                 TO WS-NAME-LIS                                                 
                                                                                
SMR         MOVE 'CSRELDOC' TO WS-NAME-PGM                                      
                                                                                
            PERFORM 2500I-PRINT-TITLE THRU                                      
                    2500F-PRINT-TITLE.                                          
                                                                                
       1000F-BEGIN. EXIT.                                                       
                                                                                
                                                                                
       2000I-PROCESS.                                                           
                                                                                
                                                                                
SMR   *      READ RELACION INTO CR-RELA                                         
                                                                                
SMR   *         EVALUATE WS-FS-RELA                                             
                                                                                
SMR   *           WHEN '00'                                                     
                                                                                
SMR   *              PERFORM 2100I-MOVE-DETAIL THRU                             
SMR   *                      2100F-MOVE-DETAIL                                  
                                                                                
SMR   *              PERFORM 2200I-PRINT-DETAIL THRU                            
SMR   *                      2200F-PRINT-DETAIL                                 
                                                                                
SMR   *           WHEN '10'                                                     
                                                                                
SMR   *              DISPLAY 'FIN DE ARCHIVO'                                   
SMR   *              SET WS-EOF TO TRUE                                         
                                                                                
SMR   *           WHEN OTHER                                                    
                                                                                
SMR   *              DISPLAY "* ERROR EN READ ENTRADA = " WS-FS-RELA            
SMR   *              MOVE 9999 TO RETURN-CODE                                   
SMR   *              SET WS-EOF TO TRUE                                         
                                                                                
SMR   *         END-EVALUATE.                                                   
                                                                                
SMR   * LECTURA SECUENCIAL DE LAS FILAS DEL CURSOR                              
SMR   * RECUPERADAS DE LA TABLA DB2 CSRELAC                                     
                                                                                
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
                                                                                
SMR              DISPLAY AL-CS-FEC-ALTA                                         
SMR             EVALUATE SQLCODE                                                
                                                                                
SMR               WHEN ZEROS                                                    
                                                                                
SMR                  PERFORM 2100I-MOVE-DETAIL THRU                             
SMR                          2100F-MOVE-DETAIL                                  
                                                                                
SMR                  PERFORM 2200I-PRINT-DETAIL THRU                            
SMR                          2200F-PRINT-DETAIL                                 
                                                                                
SMR               WHEN +100                                                     
                                                                                
SMR                  DISPLAY 'FIN DE ARCHIVO'                                   
SMR                  SET WS-EOF TO TRUE                                         
                                                                                
SMR               WHEN OTHER                                                    
                                                                                
SMR              DISPLAY 'ERROR EN FETCH CURSOR RELACION = ' WS-SQLCODE         
SMR              SET WS-EOF TO TRUE                                             
                                                                                
SMR             END-EVALUATE.                                                   
                                                                                
       2000F-PROCESS. EXIT.                                                     
                                                                                
                                                                                
       2100I-MOVE-DETAIL.                                                       
                                                                                
SMR   *    MOVE CR-TIP-DOC        TO IMP-TIPDOC                                 
SMR   *    MOVE CR-NRO-DOC        TO IMP-NRODOC                                 
                                                                                
SMR        MOVE AL-CS-TIP-DOC        TO IMP-TIPDOC                              
SMR        MOVE AL-CS-NRO-DOC        TO IMP-NRODOC                              
                                                                                
      *    PERFORM 2300I-SEARCH-CUST THRU                                       
      *            2300F-SEARCH-CUST                                            
                                                                                
SMR   *    MOVE CR-NRO-CAJA       TO IMP-NROBOX                                 
SMR   *    MOVE CR-NRO-CUENTA      TO IMP-NROCTA                                
SMR   *    MOVE CR-AUT-TDOC        TO IMP-TIPAUT                                
SMR   *    MOVE CR-AUT-NDOC        TO IMP-NROAUT                                
SMR   *    MOVE CR-PORC-BONIF-COMI TO IMP-BONIF                                 
SMR   *    MOVE CR-FECHA-ALTA      TO WS-DATE.                                  
SMR   *    MOVE WS-DATE-DAY     TO IMP-ALTA-DAY                                 
SMR   *    MOVE WS-DATE-MONTH   TO IMP-ALTA-MONTH                               
SMR   *    MOVE WS-DATE-YEAR    TO IMP-ALTA-YEAR.                               
                                                                                
SMR        MOVE AL-CS-NRO-CAJA       TO IMP-NROBOX                              
SMR        MOVE AL-CS-NRO-CUENTA     TO IMP-NROCTA                              
SMR        MOVE AL-CS-TIP-DOC-AUT    TO IMP-TIPAUT                              
SMR        MOVE AL-CS-NRO-DOC-AUT    TO IMP-NROAUT                              
SMR        MOVE AL-CS-POR-BONIF-COMI TO IMP-BONIF                               
SMR        MOVE AL-CS-FEC-ALTA       TO WS-COPY-DATE.                           
SMR        MOVE WS-COPY-DATE-DAY     TO IMP-ALTA-DAY                            
SMR        MOVE WS-COPY-DATE-MONTH   TO IMP-ALTA-MONTH                          
SMR        MOVE WS-COPY-DATE-YEAR    TO IMP-ALTA-YEAR.                          
                                                                                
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
                                                                                
                                                                                
                                                                                
SMR   *2300I-SEARCH-CUST.                                                       
                                                                                
                                                                                
SMR   *    MOVE CR-AUT-TDOC TO KEY-TIPDOC                                       
SMR   *    MOVE CR-AUT-NDOC TO KEY-NRODOC                                       
                                                                                
SMR   *    READ CLIENTE INTO REG-CLIENTE                                        
                                                                                
SMR   *       KEY IS KEY-CLI                                                    
                                                                                
SMR   *         INVALID KEY                                                     
                                                                                
SMR   *            DISPLAY '* ERROR: CLIENTE NO ENCONTRADO'                     
                                                                                
SMR   *         NOT INVALID KEY                                                 
                                                                                
SMR   *             MOVE CLI-NOMAPE TO IMP-NOMAPE.                              
                                                                                
SMR   *2300F-SEARCH-CUST. EXIT.                                                 
                                                                                
                                                                                
                                                                                
       2500I-PRINT-TITLE.                                                       
                                                                                
SMR   *    COPY TITIMP3.                                                        
                                                                                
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
                                                                                
SMR   *    CLOSE CLIENTE                                                        
                                                                                
SMR   *    IF WS-FS-CLI IS NOT EQUAL '00'                                       
      *       DISPLAY 'ERROR EN CLOSE CLIENTE = ' WS-FS-CLI                     
      *       MOVE 9999 TO RETURN-CODE                                          
      *       SET WS-EOF TO TRUE                                                
      *    END-IF.                                                              
                                                                                
                                                                                
           CLOSE LISTADO                                                        
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL '00'                                     
              DISPLAY 'ERROR EN CLOSE LISTADO  = ' WS-FS-LISTA                  
              MOVE 9999 TO RETURN-CODE                                          
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
                                                                                
SMR   *    CLOSE RELACION                                                       
                                                                                
SMR   *    IF WS-FS-RELA IS NOT EQUAL '00'                                      
SMR   *       DISPLAY 'ERROR EN CLOSE RELACION = ' WS-FS-RELA                   
SMR   *       MOVE 9999 TO RETURN-CODE                                          
SMR   *       SET WS-EOF TO TRUE                                                
SMR   *    END-IF.                                                              
                                                                                
       9999F-END. EXIT.                                                         

