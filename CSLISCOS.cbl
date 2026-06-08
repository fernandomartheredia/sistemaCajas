       IDENTIFICATION DIVISION.                                                 
       PROGRAM-ID CSLISCOS.                                                     
       AUTHOR. SMRKRALJEVIC.                                                    
                                                                                
      ******************************************************************        
      *  SISTEMA DE CAJAS DE SEGURIDAD                                 *        
      *                                                                *        
      *  LISTADO CAJAS DE SEGURIDAD Y SUS COMISIONES                   *        
      *  ORDENADOS POR NRO DE CAJA                                     *        
      *  DE SEGURIDAD                                                  *        
      *                                                                *        
      ******************************************************************        
SMR   *  FECHA:  **   11/12/2023                                       *        
      ******************************************************************        
                                                                                
       ENVIRONMENT DIVISION.                                                    
       CONFIGURATION SECTION.                                                   
                                                                                
       SPECIAL-NAMES.                                                           
           DECIMAL-POINT IS COMMA.                                              
                                                                                
       INPUT-OUTPUT SECTION.                                                    
                                                                                
       FILE-CONTROL.                                                            
SMR   * SE ELIMINA LA COPY DEL ARCHIVO ALU0054.CAJAS.KSDS.VSAM                  
SMR   * PORQUE YA NO SE ACCEDE AL MISMO                                         
SMR   *COPY CFSELCAJ.                                                           
                                                                                
SMR   * SE ELIMINA SELECT DEL ARCHIVO                                           
                                                                                
SMR   * LAYOUT FILE DESCRIPCION DE CAJAS DE SEGURIDAD                           
SMR   *      SELECT DESCRIPCION ASSIGN TO DDDESCRI                              
SMR   *      ORGANIZATION IS INDEXED                                            
SMR   *      ACCESS MODE IS RANDOM                                              
SMR   *      RECORD KEY IS KEY-BOX-TYPE                                         
SMR   *      FILE STATUS IS WS-FS-DESCRIP.                                      
SMR   *                                                                         
             SELECT LISTADO ASSIGN DDLISTA                                      
             FILE STATUS  IS WS-FS-LISTA.                                       
                                                                                
                                                                                
       DATA DIVISION.                                                           
       FILE SECTION.                                                            
                                                                                
SMR   * SE ELIMINA LA COPY DEL ARCHIVO                                          
SMR   *FD CAJA.                                                                 
SMR   *COPY CFDFCAJ.                                                            
                                                                                
SMR   * SE ELIMINA LA FD DEL ARCHIVO DE DESCRIPCION PORQUE                      
SMR   * NO SE ACEDERA , EN SU LUGAR SE ACCEDE A TABLA CSOBSERV                  
                                                                                
SMR   *FD DESCRIPCION.                                                          
SMR   *01 REG-DESCRIP.                                                          
SMR   *   03 KEY-BOX-TYPE        PIC X(03).                                     
SMR   *   03 FILLER              PIC X(77).                                     
                                                                                
       FD LISTADO                                                               
            BLOCK CONTAINS 0 RECORDS                                            
            RECORDING MODE IS F.                                                
                                                                                
       01 REG-LISTA  PIC X(132).                                                
                                                                                
      ******************************************************************        
       WORKING-STORAGE SECTION.                                                 
      ******************************************************************        
                                                                                
       01  WS-INICIO     PIC X(30) VALUE 'INICIO WORKING STORAGE'.              
                                                                                
SMR   *********** FILE STATUS ***********                                       
SMR   * NO SE NECESITA CONTROLAR EL FILE STATUS DE AMBOS ARCHIVOS               
SMR   * KSDS.VSAM DADO QUE SE REEMPLAZAN POR TABLAS DB2                         
                                                                                
SMR   *77  WS-FS-BOX               PIC XX          VALUE SPACES.                
SMR   *77  WS-FS-DESCRIP           PIC XX          VALUE SPACES.                
       77  WS-FS-LISTA             PIC XX          VALUE SPACES.                
                                                                                
      *********** CONTADOR PAGINAS Y LINEAS ***********                         
                                                                                
       77 WS-COUNT-LINE           PIC 99             VALUE 68.                  
       77 WS-COUNT-PAGE           PIC 99             VALUE 01.                  
                                                                                
SMR   * VARIABLE PARA CONTROLAR SQLCODE EN SQL                                  
                                                                                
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
                                                                                
SMR   * PARA ACCEDER A DB2 SE DEBE INCLUIR EL AREA DE COMUNICACIONES            
SMR   * DE SQL                                                                  
                                                                                
SMR   *****************************************************************         
SMR   * INCLUDE AREA COMUNICACIONES SQL                                         
SMR   *****************************************************************         
SMR             EXEC SQL                                                        
                                                                                
SMR               INCLUDE SQLCA                                                 
                                                                                
SMR             END-EXEC.                                                       
                                                                                
SMR   * SE INCLUYE EL DCLGEN DE LA TABLA CSMAES                                 
                                                                                
SMR   *****************************************************************         
SMR   * INCLUDE TABLA DB2 CSMAES                                                
SMR   *****************************************************************         
SMR             EXEC SQL                                                        
                                                                                
SMR               INCLUDE CSMAES                                                
                                                                                
SMR             END-EXEC.                                                       
                                                                                
SMR   * SE INCLUYE EL DCLGEN DE LA TABLA CSOBSERV                               
                                                                                
SMR   *****************************************************************         
SMR   * INCLUDE TABLA DB2 CSOBSERV                                              
SMR   *****************************************************************         
SMR             EXEC SQL                                                        
                                                                                
SMR               INCLUDE CSOBSERV                                              
                                                                                
SMR             END-EXEC.                                                       
                                                                                
SMR   * SE DECLARA EL CURSOR QUE RECUPERA LAS CAJAS DE SEGURIDAD DE             
SMR   * LA TABLA CSMAES Y SU DESCRIPCION DE LA TABAL CSOBSERV                   
                                                                                
SMR   *         EXEC SQL                                                        
SMR   *           DECLARE CURBOX CURSOR                                         
SMR   *           FOR                                                           
SMR   *           SELECT A.CS_NRO_CAJA,                                         
SMR   *                  A.CS_TIP_CAJA,                                         
SMR   *                  B.CS_COMI,                                             
SMR   *                  A.CS_MARCA_ACTIVA,                                     
SMR   *                  A.CS_ID_LLAVE                                          
SMR   *           FROM ALU0054.CSMAES A                                         
SMR   *           INNER JOIN                                                    
SMR   *                ALU0054.CSOBSERV B                                       
SMR   *           ON A.CS_TIP_CAJA = B.CS_TIP_CAJA                              
SMR   *           ORDER BY CS_NRO_CAJA                                          
SMR   *        END-EXEC.                                                        
                                                                                
SMR            EXEC SQL                                                         
SMR                DECLARE CURBOX CURSOR FOR                                    
SMR                SELECT CS_NRO_CAJA, CS_TIP_CAJA, CS_MARCA_ACTIVA,            
SMR             CS_ID_LLAVE                                                     
SMR                    FROM ALU0054.CSMAES                                      
SMR            END-EXEC.                                                        
                                                                                
       01  WS-FIN         PIC X(30) VALUE 'FINAL WORKING STORAGE'.              
                                                                                
SMR   ******************************************************************        
SMR   *                                                                *        
SMR   * LAYOUT ARCHIVOS                                                *        
SMR   *                                                                *        
SMR   ******************************************************************        
SMR   * SE ELIMINAN LAS COPYS DE LOS ARCHIVOS CAJAS Y DESCRIPCION               
SMR   * DADO QUE YA NO SE USARAN SINO QUE SE ACCEDE A TABLAS DB2                
SMR                                                                             
SMR   *COPY CSCAJA.                                                             
SMR   *COPY CSDESC.                                                             
                                                                                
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
          03 FILLER          PIC X(12) VALUE 'TIPO        '.                    
          03 FILLER          PIC X(15) VALUE 'COMISION       '.                 
          03 FILLER          PIC X(16) VALUE 'DISPONIBILIDAD  '.                
          03 FILLER          PIC X(09) VALUE 'IDLLAVE  '.                       
                                                                                
                                                                                
       01 IMP-LINE.                                                             
          03 IMP-LIN-ONE     PIC X(29) VALUE ALL '-'.                           
          03 IMP-LI-TWO      PIC X(02) VALUE '><'.                              
          03 IMP-LI-THREE    PIC X(28) VALUE ALL '-'.                           
                                                                                
                                                                                
       01 IMP-DETAIL.                                                           
          03 SEP00               PIC X(03)     VALUE SPACES.                    
          03 IMP-IDBOX           PIC ZZ9       VALUE ZEROS.                     
          03 SEP01               PIC X(06)     VALUE SPACES.                    
          03 IMP-TYPEBOX         PIC X(06)     VALUE ZEROS.                     
          03 SEP02               PIC X(03)     VALUE SPACES.                    
          03 IMP-COMISION        PIC Z(08)9,99 VALUE SPACES.                    
          03 SEP03               PIC X(08)     VALUE SPACES.                    
          03 IMP-MARK            PIC X(07)     VALUE SPACES.                    
          03 SEP04               PIC X(07)     VALUE SPACES.                    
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
                                                                                
SMR   * NO SE ABRE ARCHIVO DE CAJAS ES REEMPLAZADO POR TABLA CSMAES             
                                                                                
SMR   *   OPEN INPUT CAJA.                                                      
                                                                                
SMR   *    IF WS-FS-BOX NOT EQUAL '00'                                          
SMR   *       DISPLAY 'ERROR EN OPEN CAJAS = ' WS-FS-BOX                        
SMR   *       MOVE 9999 TO RETURN-CODE                                          
SMR   *       SET WS-EOF TO TRUE                                                
SMR   *    END-IF.                                                              
                                                                                
SMR   * NO SE ABRE ARCHIVO DE DESCRIP SE REEMPLAZA POR TABLA CSOBSERV           
                                                                                
SMR   *    OPEN INPUT DESCRIPCION.                                              
                                                                                
SMR   *    IF WS-FS-DESCRIP IS NOT EQUAL '00'                                   
SMR   *       DISPLAY 'ERROR EN OPEN DESCRIPCION = ' WS-FS-DESCRIP              
SMR   *       MOVE 9999 TO RETURN-CODE                                          
SMR   *      SET WS-EOF TO TRUE                                                 
SMR   *    END-IF.                                                              
                                                                                
                                                                                
           OPEN OUTPUT LISTADO.                                                 
                                                                                
           IF WS-FS-LISTA IS NOT EQUAL '00'                                     
              DISPLAY 'ERROR EN OPEN LISTADO = ' WS-FS-LISTA                    
              MOVE 9999 TO RETURN-CODE                                          
              SET WS-EOF TO TRUE                                                
            END-IF.                                                             
                                                                                
SMR   * SE ABRE EL CURSOS PARA RECUPERAR FILAS DE LA TABLA CSMAES               
                                                                                
SMR   ******************************************************************        
SMR   *                                                                *        
SMR   * APERTURA DEL CURSOR DE CAJAS DE SEGURIDAD                      *        
SMR   *                                                                *        
SMR   ******************************************************************        
                                                                                
SMR         EXEC SQL                                                            
SMR            OPEN CURBOX                                                      
SMR         END-EXEC.                                                           
                                                                                
SMR         IF SQLCODE NOT EQUAL ZEROS                                          
SMR            MOVE SQLCODE   TO WS-SQLCODE                                     
SMR            DISPLAY 'ERROR OPEN CURSOR CAJAS     = ' WS-SQLCODE              
SMR         END-IF.                                                             
                                                                                
            MOVE 'LISTADO CAJAS DE SEGURIDAD POR TIPO Y COMISION'               
                                                                                
                 TO WS-NAME-LIS                                                 
                                                                                
SMR         MOVE 'CSLISCOS' TO WS-NAME-PGM                                      
                                                                                
            PERFORM 2500I-PRINT-TITLE THRU                                      
                    2500F-PRINT-TITLE.                                          
                                                                                
       1000F-BEGIN. EXIT.                                                       
                                                                                
                                                                                
       2000I-PROCESS.                                                           
                                                                                
SMR   * NO SE LEE EL ARCHIVO ALU0054.CAJAS.KSDS.VSAM                            
SMR   * SE REEMPLAZA POR TABLA DB2 CSMAES                                       
                                                                                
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
                                                                                
SMR   *              DISPLAY "* MRROR EN READ ENTRADA = " WS-FS-BOX             
SMR   *              MOVE 9999 TO RETURN-CODE                                   
SMR   *              SET WS-EOF TO TRUE                                         
                                                                                
SMR   *         END-EVALUATE.                                                   
                                                                                
SMR   * SE REALIZA FETCH EN LA TABLA  DB2 CSMAES Y                              
SMR   * SELECT EN LA TABLA DB2 CSOBSERV                                         
                                                                                
SMR         EXEC SQL                                                            
                                                                                
SMR           FETCH CURBOX                                                      
SMR           INTO :MA-CS-NRO-CAJA,                                             
SMR                :MA-CS-TIP-CAJA,                                             
SMR                :MA-CS-MARCA-ACTIVA,                                         
SMR                :MA-CS-ID-LLAVE                                              
SMR         END-EXEC.                                                           
                                                                                
SMR   * SE EVALUA EL SQLCODE                                                    
                                                                                
SMR             EVALUATE SQLCODE                                                
                                                                                
SMR               WHEN ZEROS                                                    
                                                                                
SMR                  PERFORM 2300I-SEARCH-COMIS                                 
SMR                     THRU 2300F-SEARCH-COMIS                                 
                                                                                
SMR                  PERFORM 2100I-MOVE-DETAIL                                  
SMR                     THRU 2100F-MOVE-DETAIL                                  
                                                                                
SMR                  PERFORM 2200I-PRINT-DETAIL                                 
SMR                     THRU 2200F-PRINT-DETAIL                                 
                                                                                
SMR               WHEN +100                                                     
                                                                                
SMR                  DISPLAY 'FIN DE TABLA CSMAES'                              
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
                                                                                
             MOVE OB-CS-COMI TO IMP-COMISION                                    
                                                                                
           EVALUATE MA-CS-MARCA-ACTIVA                                          
                                                                                
           WHEN 'O'                                                             
                                                                                
             MOVE 'OCUPADA' TO IMP-MARK                                         
                                                                                
           WHEN 'L'                                                             
                                                                                
             MOVE 'LIBRE' TO IMP-MARK                                           
                                                                                
           END-EVALUATE.                                                        
                                                                                
           MOVE MA-CS-ID-LLAVE  TO IMP-IDKEY .                                  
                                                                                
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
                                                                                
                                                                                
SMR   * NO SE ACCEDE POR CLAVE AL ARCHIVO DESCRIPCION.KSDS.VSAM                 
SMR   * LA COMISION SE OBTIENE CON UN SELECT DE LA TABLA CSOBSERV               
                                                                                
       2300I-SEARCH-COMIS.                                                      
SMR                                                                             
SMR   *    MOVE CS-TIP-CAJA TO KEY-BOX-TYPE                                     
                                                                                
SMR   *    READ DESCRIPCION INTO CD-CAJA                                        
                                                                                
SMR   *       KEY IS KEY-BOX-TYPE                                               
                                                                                
SMR   *         INVALID KEY                                                     
                                                                                
SMR   *            DISPLAY '* ERROR: COMISION NO ENCONTRADA'                    
                                                                                
SMR   *         NOT INVALID KEY                                                 
                                                                                
SMR   *             MOVE CD-COMISION TO IMP-COMISION.                           
                                                                                
SMR        EXEC SQL                                                             
SMR                SELECT CS_COMI INTO :OB-CS-COMI                              
MMR                FROM ALU0054.CSOBSERV                                        
SMR                WHERE CS_TIP_CAJA = :MA-CS-TIP-CAJA                          
SMR        END-EXEC.                                                            
                                                                                
                                                                                
SMR             EVALUATE SQLCODE                                                
                                                                                
SMR               WHEN ZEROS                                                    
                                                                                
SMR                   CONTINUE                                                  
                                                                                
SMR               WHEN +100                                                     
                                                                                
SMR                  DISPLAY 'FIN DE TABLA CSOBSERV'                            
SMR                  SET WS-EOF TO TRUE                                         
                                                                                
SMR               WHEN OTHER                                                    
                                                                                
SMR                  MOVE SQLCODE TO WS-SQLCODE                                 
SMR                  DISPLAY "* ERROR EN SELECT CSOBSERV = " WS-SQLCODE         
SMR                  MOVE 9999 TO RETURN-CODE                                   
SMR                  SET WS-EOF TO TRUE                                         
                                                                                
SMR             END-EVALUATE.                                                   
                                                                                
       2300F-SEARCH-COMIS. EXIT.                                                
                                                                                
                                                                                
                                                                                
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
                                                                                
SMR   * COMO NO SE ABRIO EL ARCHIVO NO ES NECESARIO CERRARLO                    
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
                                                                                
                                                                                
SMR   * COMO NO SE ABRIO EL ARCHIVO NO ES NECESARIO CERRARLO                    
SMR   *    CLOSE DESCRIPCION                                                    
                                                                                
SMR   *    IF WS-FS-DESCRIP IS NOT EQUAL '00'                                   
SMR   *       DISPLAY 'ERROR EN CLOSE RELACION = ' WS-FS-DESCRIP                
SMR   *       MOVE 9999 TO RETURN-CODE                                          
SMR   *       SET WS-EOF TO TRUE                                                
SMR   *    END-IF.                                                              
                                                                                
SMR   * SE CIERRA EL CURSOR                                                     
                                                                                
SMR        EXEC SQL CLOSE CURBOX END-EXEC.                                      
                                                                                
SMR        MOVE SQLCODE TO WS-SQLCODE                                           
                                                                                
SMR         IF SQLCODE NOT EQUAL ZEROS                                          
SMR            MOVE SQLCODE   TO WS-SQLCODE                                     
SMR            DISPLAY 'ERROR CLOSE CURSOR CAJAS     = ' WS-SQLCODE             
SMR         END-IF.                                                             
                                                                                
       9999F-END. EXIT.                                                         

