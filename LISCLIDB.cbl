       IDENTIFICATION DIVISION.                                                 
       PROGRAM-ID LISCLIDB.                                                     
       AUTHOR. SMRKRALJEVIC.                                                    
                                                                                
      ******************************************************************        
      *  SISTEMA DE CAJAS DE SEGURIDAD                                 *        
      *                                                                *        
      *  LISTADOR DE CLIENTES CON DOS LISTADOS:                        *        
      *  ORDENADOS POR TIPO Y NÚMERO DE DOCUMENTO                      *        
      *  ORDENADOS POR NOMBRE Y APELLIDO                               *        
      *                                                                *        
      *  EL TIPO DE LISTADO SE INCLUYE POR SYSIN                       *        
      *  ACCESO A TABLA DB2 ALU0054.CSCLIENT                           *        
      *                                                                *        
      ******************************************************************        
      *  FECHA:  **   02/02/2023                                       *        
      ******************************************************************        
                                                                                
       ENVIRONMENT DIVISION.                                                    
       CONFIGURATION SECTION.                                                   
                                                                                
       SPECIAL-NAMES.                                                           
           DECIMAL-POINT IS COMMA.                                              
                                                                                
       INPUT-OUTPUT SECTION.                                                    
                                                                                
       FILE-CONTROL.                                                            
                                                                                
             SELECT CUSBYDNI ASSIGN DDLIST1                                     
             FILE STATUS  IS WS-FS-LIST1.                                       
                                                                                
             SELECT CUSBYNOM ASSIGN DDLIST2                                     
             FILE STATUS  IS WS-FS-LIST2.                                       
                                                                                
       DATA DIVISION.                                                           
       FILE SECTION.                                                            
                                                                                
       FD CUSBYDNI                                                              
            BLOCK CONTAINS 0 RECORDS                                            
            RECORDING MODE IS F.                                                
                                                                                
       01 REG-LISTONE  PIC X(132).                                              
                                                                                
       FD CUSBYNOM                                                              
            BLOCK CONTAINS 0 RECORDS                                            
            RECORDING MODE IS F.                                                
                                                                                
       01 REG-LISTTWO PIC X(132).                                               
                                                                                
                                                                                
      ******************************************************************        
       WORKING-STORAGE SECTION.                                                 
      ******************************************************************        
       01  WS-INICIO     PIC X(30) VALUE 'INICIO WORKING STORAGE'.              
                                                                                
      *********** FILE STATUS ***********                                       
                                                                                
       77  WS-FS-LIST1             PIC XX          VALUE SPACES.                
       77  WS-FS-LIST2             PIC XX          VALUE SPACES.                
       77  WS-SYSIN                PIC 9           VALUE ZEROS.                 
                                                                                
      *********** CONTADOR PAGINAS Y LINEAS ***********                         
                                                                                
       77 WS-COUNT-LINE1           PIC 99             VALUE 68.                 
       77 WS-COUNT-PAGE1           PIC 99             VALUE 01.                 
       77 WS-COUNT-LINE2           PIC 99             VALUE 68.                 
       77 WS-COUNT-PAGE2           PIC 99             VALUE 01.                 
       77 WS-SQLCODE    PIC +++999 USAGE DISPLAY VALUE ZEROS.                   
                                                                                
      *********** FIN LECTURA ***********                                       
                                                                                
       01  WS-END-READ            PIC X.                                        
           88 WS-EOF                        VALUE 'Y'.                          
           88 WS-NOT-EOF                    VALUE 'N'.                          
                                                                                
      *********** FECHA ACTUAL ********                                         
                                                                                
       01 WS-CURRENT-DATE-TIME.                                                 
          05 WS-CURRENT-DATE.                                                   
             10 WS-CURRENT-DATE-YEAR         PIC 9(4).                          
             10 WS-CURRENT-DATE-MONTH        PIC 9(2).                          
             10 WS-CURRENT-DATE-DAY          PIC 9(2).                          
          05 WS-CURRENT-TIME.                                                   
             10 WS-CURRENT-TIME-HOUR         PIC 9(2).                          
             10 WS-CURRENT-TIME-MINUTE       PIC 9(2).                          
             10 WS-CURRENT-TIME-SECOND       PIC 9(2).                          
             10 WS-CURRENT-TIME-MILLIS       PIC 9(2).                          
      *   05 WS-DIFF-FROM-GMT                PIC S9(4).                         
                                                                                
                                                                                
       01 WS-DATE-ACCEPT.                                                       
          03 WS-ACC-YEAR               PIC 9(2).                                
          03 WS-ACC-MONTH              PIC 9(2).                                
          03 WS-ACC-DAY                PIC 9(2).                                
                                                                                
       01 WS-CENTURY.                                                           
          03 WS-CENT               PIC 9(2)       VALUE 20.                     
          03 WS-CENT-YEAR          PIC 9(2).                                    
                                                                                
       01 WS-LIS-DATE.                                                          
          03 WS-LIS-DATE-YEAR      PIC 9999           VALUE ZEROS.              
          03 FILLER                PIC X              VALUE ' '.                
          03 WS-LIS-DATE-MONTH     PIC 99             VALUE ZEROS.              
          03 FILLER                PIC X              VALUE ' '.                
          03 WS-LIS-DATE-DAY       PIC 99             VALUE ZEROS.              
                                                                                
       01 WS-FILLED-BLANK        PIC X(133)         VALUE ALL ' '.              
                                                                                
                                                                                
      ******************************************************************        
      *                                                                *        
      * LAYOUT LISTADO DE CLIENTES                                     *        
      *                                                                *        
      ******************************************************************        
                                                                                
       01  WS-SUBTITLE1-LIS1.                                                   
           03  FILLER                    PIC X(04) VALUE SPACES.                
           03  FILLER                    PIC X(06) VALUE 'TIPDOC'.              
           03  FILLER                    PIC X(09) VALUE SPACES.                
           03  FILLER                    PIC X(06) VALUE 'NUMDOC'.              
           03  FILLER                    PIC X(13) VALUE SPACES.                
           03  FILLER                    PIC X(06) VALUE 'NROCLI'.              
           03  FILLER                    PIC X(13) VALUE SPACES.                
           03  FILLER                    PIC X(17)                              
                                              VALUE 'NOMBRE Y APELLIDO'.        
           03  FILLER                    PIC X(19) VALUE SPACES.                
           03  FILLER                    PIC X(6)  VALUE 'FECNAC'.              
           03  FILLER                    PIC X(10) VALUE SPACES.                
           03  FILLER                    PIC X(06) VALUE 'SEXO'.                
                                                                                
       01  WS-SUBTITLE2-LIS1.                                                   
           03  FILLER                    PIC X(08) VALUE SPACES.                
           03  FILLER                    PIC X(09) VALUE 'DOMICILIO'.           
           03  FILLER                    PIC X(24) VALUE SPACES.                
           03  FILLER                    PIC X(09) VALUE 'LOCALIDAD'.           
           03  FILLER                    PIC X(13) VALUE SPACES.                
           03  FILLER                    PIC X(05) VALUE 'EMAIL'.               
           03  FILLER                    PIC X(31) VALUE SPACES.                
           03  FILLER                    PIC X(08) VALUE 'TELEFONO'.            
                                                                                
       01  WS-DETAIL1-LIS1.                                                     
           03  FILLER                    PIC X(04) VALUE SPACES.                
           03  WS-DET1-TIPDOC            PIC X(02) VALUE SPACES.                
           03  FILLER                    PIC X(13) VALUE SPACES.                
           03  WS-DET1-NUMDOC            PIC 9(11) VALUE ZEROS.                 
           03  FILLER                    PIC X(08) VALUE SPACES.                
           03  WS-DET1-NROCLI            PIC 9(03) VALUE ZEROS.                 
           03  FILLER                    PIC X(16) VALUE SPACES.                
           03  WS-DET1-NOMAPE            PIC X(30) VALUE SPACES.                
           03  FILLER                    PIC X(06) VALUE SPACES.                
           03  WS-DET1-FECNAC.                                                  
               05 WS-DET1-DAY            PIC 99    VALUE ZEROS.                 
               05 FILLER                 PIC X     VALUE '-'.                   
               05 WS-DET1-MONTH          PIC 99    VALUE ZEROS.                 
               05 FILLER                 PIC X     VALUE '-'.                   
               05 WS-DET1-YEAR           PIC 9999  VALUE ZEROS.                 
           03  FILLER                    PIC X(06) VALUE SPACES.                
           03  WS-DET1-SEXO              PIC X(01) VALUE SPACES.                
                                                                                
       01  WS-DETAIL2-LIS1.                                                     
           03  FILLER                    PIC X(08) VALUE SPACES.                
           03  WS-DET1-DOMIC             PIC X(30) VALUE SPACES.                
           03  FILLER                    PIC X(03) VALUE SPACES.                
           03  WS-DET1-LOCAL             PIC X(15) VALUE SPACES.                
           03  FILLER                    PIC X(07) VALUE SPACES.                
           03  WS-DET1-EMAIL             PIC X(30) VALUE SPACES.                
           03  FILLER                    PIC X(06) VALUE SPACES.                
           03  WS-DET1-TELEF             PIC X(15) VALUE SPACES.                
                                                                                
                                                                                
       01  WS-SUBTITLE1-LIS2.                                                   
           03  FILLER                    PIC X(05) VALUE SPACES.                
           03  FILLER                    PIC X(17)                              
                                              VALUE 'NOMBRE Y APELLIDO'.        
           03  FILLER                    PIC X(13) VALUE SPACES.                
           03  FILLER                    PIC X(06) VALUE 'TIPDOC'.              
           03  FILLER                    PIC X(09) VALUE SPACES.                
           03  FILLER                    PIC X(06) VALUE 'NUMDOC'.              
           03  FILLER                    PIC X(13) VALUE SPACES.                
           03  FILLER                    PIC X(06) VALUE 'NROCLI'.              
           03  FILLER                    PIC X(07) VALUE SPACES.                
           03  FILLER                    PIC X(06) VALUE 'FECNAC'.              
           03  FILLER                    PIC X(12) VALUE SPACES.                
           03  FILLER                    PIC X(06) VALUE 'SEXO'.                
                                                                                
       01  WS-SUBTITLE2-LIS2.                                                   
           03  FILLER                    PIC X(12) VALUE SPACES.                
           03  FILLER                    PIC X(09) VALUE 'DOMICILIO'.           
           03  FILLER                    PIC X(22) VALUE SPACES.                
           03  FILLER                    PIC X(09) VALUE 'LOCALIDAD'.           
           03  FILLER                    PIC X(13) VALUE SPACES.                
           03  FILLER                    PIC X(05) VALUE 'EMAIL'.               
           03  FILLER                    PIC X(25) VALUE SPACES.                
           03  FILLER                    PIC X(08) VALUE 'TELEFONO'.            
                                                                                
       01  WS-DETAIL1-LIS2.                                                     
           03  FILLER                    PIC X(05) VALUE SPACES.                
           03  WS-DET2-NOMAPE            PIC X(30) VALUE SPACES.                
           03  FILLER                    PIC X(02) VALUE SPACES.                
           03  WS-DET2-TIPDOC            PIC X(02) VALUE SPACES.                
           03  FILLER                    PIC X(13) VALUE SPACES.                
           03  WS-DET2-NUMDOC            PIC 9(11) VALUE ZEROS.                 
           03  FILLER                    PIC X(08) VALUE SPACES.                
           03  WS-DET2-NROCLI            PIC 9(03) VALUE ZEROS.                 
           03  FILLER                    PIC X(10) VALUE SPACES.                
           03  WS-DET2-FECNAC.                                                  
               05 WS-DET2-DAY            PIC 99    VALUE ZEROS.                 
               05 FILLER                 PIC X     VALUE '-'.                   
               05 WS-DET2-MONTH          PIC 99    VALUE ZEROS.                 
               05 FILLER                 PIC X     VALUE '-'.                   
               05 WS-DET2-YEAR           PIC 9999  VALUE ZEROS.                 
           03  FILLER                    PIC X(08) VALUE SPACES.                
           03  WS-DET2-SEXO              PIC X     VALUE SPACES.                
                                                                                
       01  WS-DETAIL2-LIS2.                                                     
           03  FILLER                    PIC X(12) VALUE SPACES.                
           03  WS-DET2-DOMIC             PIC X(30) VALUE SPACES.                
           03  FILLER                    PIC X(01) VALUE SPACES.                
           03  WS-DET2-LOCAL             PIC X(15) VALUE SPACES.                
           03  FILLER                    PIC X(07) VALUE SPACES.                
           03  WS-DET2-EMAIL             PIC X(30) VALUE SPACES.                
           03  FILLER                    PIC X(01) VALUE SPACES.                
           03  WS-DET2-TELEF             PIC X(15) VALUE SPACES.                
                                                                                
       01 WS-FILLED             PIC X(132) VALUE ALL '*'.                       
                                                                                
       01 WS-TITLE-CENTRAL.                                                     
          03 FILLER             PIC X(02)  VALUE '* '.                          
          03 WS-NAME-PGM        PIC X(10)  VALUE 'PGMXXXXX'.                    
          03 FILLER             PIC X(34)  VALUE SPACES.                        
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
                                                                                
       01  WS-FIN         PIC X(30) VALUE 'FINAL WORKING STORAGE'.              
      *****************************************************************         
      * INCLUDE AREA COMUNICACIONES                                             
      *****************************************************************         
                EXEC SQL                                                        
                                                                                
                  INCLUDE SQLCA                                                 
                                                                                
                END-EXEC.                                                       
                                                                                
      *****************************************************************         
      * INCLUDE TABLA DE CLIENTES                                               
      *****************************************************************         
                EXEC SQL                                                        
                                                                                
                  INCLUDE CSCLI                                                 
                                                                                
                END-EXEC.                                                       
                                                                                
      *****************************************************************         
      * DECLARACION DEL CURSOR ORDENADO POR TIPO Y NRO DE DOCUMENTO             
      *****************************************************************         
                EXEC SQL                                                        
                  DECLARE CUR-CLI1 CURSOR                                       
                  FOR                                                           
                  SELECT CS_CLI_TDOC,                                           
                         CS_CLI_NDOC,                                           
                         CS_CLI_NRO,                                            
                         CS_CLI_NOM,                                            
                         CS_CLI_FECNAC,                                         
                         CS_CLI_DIREC,                                          
                         CS_CLI_LOC,                                            
                         CS_CLI_MAIL,                                           
                         CS_CLI_TEL,                                            
                         CS_CLI_SEX                                             
                  FROM ALU0054.CSCLIENT                                         
                  ORDER BY CS_CLI_TDOC, CS_CLI_NDOC                             
                END-EXEC.                                                       
                                                                                
      *****************************************************************         
                                                                                
      *****************************************************************         
      * DECLARACION DEL CURSOR ORDENADO POR NOMBRE Y APELLIDO                   
      *****************************************************************         
                EXEC SQL                                                        
                  DECLARE CUR-CLI2 CURSOR                                       
                  FOR                                                           
                  SELECT CS_CLI_TDOC,                                           
                         CS_CLI_NDOC,                                           
                         CS_CLI_NRO,                                            
                         CS_CLI_NOM,                                            
                         CS_CLI_FECNAC,                                         
                         CS_CLI_DIREC,                                          
                         CS_CLI_LOC,                                            
                         CS_CLI_MAIL,                                           
                         CS_CLI_TEL,                                            
                         CS_CLI_SEX                                             
                  FROM ALU0054.CSCLIENT                                         
                  ORDER BY CS_CLI_NOM                                           
                END-EXEC.                                                       
                                                                                
      *****************************************************************         
       PROCEDURE DIVISION.                                                      
                                                                                
      ******************************************************************        
      *                                                                *        
      *      CUERPO PRINCIPAL DEL PROGRAMA                             *        
      *                                                                *        
      ******************************************************************        
                                                                                
       MAIN-PROGRAM-BEGIN.                                                      
                                                                                
           PERFORM 1000I-BEGIN THRU 1000F-BEGIN.                                
                                                                                
           PERFORM 2000I-PROCESS THRU 2000F-PROCESS.                            
                                                                                
           PERFORM 9999I-END THRU 9999F-END.                                    
                                                                                
       MAIN-PROGRAM-END. GOBACK.                                                
                                                                                
                                                                                
       1000I-BEGIN.                                                             
                                                                                
      *    ACCEPT WS-DATE-ACCEPT FROM DATE.                                     
                                                                                
           MOVE FUNCTION CURRENT-DATE  TO WS-CURRENT-DATE-TIME                  
                                                                                
           ACCEPT WS-SYSIN FROM SYSIN.                                          
                                                                                
           MOVE WS-CURRENT-DATE-DAY     TO WS-DAY.                              
           MOVE WS-CURRENT-DATE-MONTH   TO WS-MONTH.                            
           MOVE WS-CURRENT-DATE-YEAR    TO WS-YEAR.                             
                                                                                
           SET WS-NOT-EOF TO TRUE.                                              
                                                                                
                                                                                
           OPEN OUTPUT CUSBYDNI.                                                
                                                                                
           IF WS-FS-LIST1 IS NOT EQUAL '00'                                     
              DISPLAY 'ERROR EN OPEN CUSTBYDNI = ' WS-FS-LIST1                  
              MOVE 9999 TO RETURN-CODE                                          
              SET WS-EOF TO TRUE                                                
            END-IF.                                                             
                                                                                
                                                                                
            OPEN OUTPUT CUSBYNOM.                                               
                                                                                
            IF WS-FS-LIST2 IS NOT EQUAL '00'                                    
               DISPLAY 'ERROR EN OPEN CUSTBYNOM = ' WS-FS-LIST2                 
               MOVE 9999 TO RETURN-CODE                                         
               SET WS-EOF TO TRUE                                               
            END-IF.                                                             
                                                                                
                                                                                
       1000F-BEGIN. EXIT.                                                       
                                                                                
                                                                                
       2000I-PROCESS.                                                           
                                                                                
             EVALUATE WS-SYSIN                                                  
                                                                                
                WHEN 1                                                          
                                                                                
      ******************************************************************        
      *                                                                *        
      * APERTURA DEL CURSOR1 DE CLIENTES                               *        
      *                                                                *        
      ******************************************************************        
                                                                                
            EXEC SQL                                                            
               OPEN CUR-CLI1                                                    
            END-EXEC                                                            
                                                                                
            IF SQLCODE NOT EQUAL ZEROS                                          
               MOVE SQLCODE   TO WS-SQLCODE                                     
               DISPLAY 'ERROR OPEN CURSOR CLIENTES     = ' WS-SQLCODE           
            END-IF                                                              
                 PERFORM  2010I-PROCESS                                         
                    THRU  2010F-PROCESS                                         
                    UNTIL WS-EOF                                                
                                                                                
                EXEC SQL                                                        
                   CLOSE CUR-CLI1                                               
                END-EXEC                                                        
                                                                                
                WHEN 2                                                          
                                                                                
      ******************************************************************        
      *                                                                *        
      * APERTURA DEL CURSOR2 DE CLIENTES                               *        
      *                                                                *        
      ******************************************************************        
                                                                                
            EXEC SQL                                                            
               OPEN CUR-CLI2                                                    
            END-EXEC                                                            
                                                                                
            IF SQLCODE NOT EQUAL ZEROS                                          
               MOVE SQLCODE   TO WS-SQLCODE                                     
               DISPLAY 'ERROR OPEN CURSOR CLIENTES     = ' WS-SQLCODE           
            END-IF                                                              
                 PERFORM  2020I-PROCESS                                         
                    THRU  2020F-PROCESS                                         
                    UNTIL WS-EOF                                                
                                                                                
                EXEC SQL                                                        
                   CLOSE CUR-CLI2                                               
                END-EXEC                                                        
                                                                                
                WHEN OTHER                                                      
                                                                                
                   DISPLAY "SYSIN INCORRECTO"                                   
                                                                                
             END-EVALUATE.                                                      
                                                                                
       2000F-PROCESS. EXIT.                                                     
                                                                                
       2010I-PROCESS.                                                           
                                                                                
             MOVE '* CLIENTE POR TIPO Y NRO DOCUMENTO *' TO WS-NAME-LIS         
             MOVE '* LISCLIDB *' TO WS-NAME-PGM                                 
      *    PERFORM 2500I-PRINT-TITLE1 THRU                                      
      *           2500F-PRINT-TITLE1                                            
                                                                                
            EXEC SQL                                                            
                                                                                
              FETCH NEXT CUR-CLI1                                               
              INTO :WS-CS-CLI-TDOC,                                             
                   :WS-CS-CLI-NDOC,                                             
                   :WS-CS-CLI-NRO,                                              
                   :WS-CS-CLI-NOM,                                              
                   :WS-CS-CLI-FECNAC,                                           
                   :WS-CS-CLI-DIREC,                                            
                   :WS-CS-CLI-LOC,                                              
                   :WS-CS-CLI-MAIL,                                             
                   :WS-CS-CLI-TEL,                                              
                   :WS-CS-CLI-SEX                                               
            END-EXEC                                                            
                                                                                
                EVALUATE SQLCODE                                                
                                                                                
                  WHEN ZEROS                                                    
                     PERFORM 2100I-MOVE-DETAIL1 THRU                            
                             2100F-MOVE-DETAIL1                                 
                                                                                
                     PERFORM 2200I-PRINT-DETAIL1 THRU                           
                             2200F-PRINT-DETAIL1                                
                  WHEN +100                                                     
                                                                                
                     DISPLAY 'FIN DE TABLA'                                     
                     SET WS-EOF TO TRUE                                         
                                                                                
                  WHEN OTHER                                                    
                     MOVE SQLCODE TO WS-SQLCODE                                 
                     DISPLAY "* ERROR EN FETCH CUR-CLI1 = " WS-SQLCODE          
                     MOVE 9999 TO RETURN-CODE                                   
                     SET WS-EOF TO TRUE                                         
                                                                                
                END-EVALUATE.                                                   
                                                                                
       2010F-PROCESS. EXIT.                                                     
                                                                                
       2020I-PROCESS.                                                           
                                                                                
            MOVE '* CLIENTE POR NOMBRE Y APELLIDO *' TO WS-NAME-LIS             
            MOVE '* LISCLIDB *' TO WS-NAME-PGM                                  
                                                                                
      *     PERFORM 2600I-PRINT-TITLE2 THRU                                     
      *             2600F-PRINT-TITLE2                                          
                                                                                
            EXEC SQL                                                            
                                                                                
              FETCH CUR-CLI2                                                    
              INTO :WS-CS-CLI-TDOC,                                             
                   :WS-CS-CLI-NDOC,                                             
                   :WS-CS-CLI-NRO,                                              
                   :WS-CS-CLI-NOM,                                              
                   :WS-CS-CLI-FECNAC,                                           
                   :WS-CS-CLI-DIREC,                                            
                   :WS-CS-CLI-LOC,                                              
                   :WS-CS-CLI-MAIL,                                             
                   :WS-CS-CLI-TEL,                                              
                   :WS-CS-CLI-SEX                                               
            END-EXEC                                                            
                                                                                
                EVALUATE SQLCODE                                                
                                                                                
                  WHEN ZEROS                                                    
                     PERFORM 2110I-MOVE-DETAIL2 THRU                            
                             2110F-MOVE-DETAIL2                                 
                                                                                
                     PERFORM 2210I-PRINT-DETAIL2 THRU                           
                             2210F-PRINT-DETAIL2                                
                  WHEN +100                                                     
                                                                                
                     DISPLAY 'FIN DE TABLA'                                     
                     SET WS-EOF TO TRUE                                         
                                                                                
                  WHEN OTHER                                                    
                     MOVE SQLCODE TO WS-SQLCODE                                 
                     DISPLAY "* ERROR EN FETCH CUR-CLI2= " WS-SQLCODE           
                     MOVE 9999 TO RETURN-CODE                                   
                     SET WS-EOF TO TRUE                                         
                                                                                
                                                                                
            END-EVALUATE.                                                       
                                                                                
                                                                                
       2020F-PROCESS. EXIT.                                                     
                                                                                
                                                                                
       2100I-MOVE-DETAIL1.                                                      
                                                                                
            MOVE WS-CS-CLI-TDOC     TO   WS-DET1-TIPDOC.                        
            MOVE WS-CS-CLI-NDOC     TO   WS-DET1-NUMDOC.                        
            MOVE WS-CS-CLI-NRO      TO   WS-DET1-NROCLI.                        
            MOVE WS-CS-CLI-NOM      TO   WS-DET1-NOMAPE.                        
            MOVE WS-CS-CLI-FECNAC   TO   WS-LIS-DATE.                           
            MOVE WS-LIS-DATE-DAY    TO   WS-DET1-DAY.                           
            MOVE WS-LIS-DATE-MONTH  TO   WS-DET1-MONTH.                         
            MOVE WS-LIS-DATE-YEAR   TO   WS-DET1-YEAR.                          
            MOVE WS-CS-CLI-DIREC    TO   WS-DET1-DOMIC.                         
            MOVE WS-CS-CLI-LOC      TO   WS-DET1-LOCAL.                         
            MOVE WS-CS-CLI-MAIL     TO   WS-DET1-EMAIL.                         
            MOVE WS-CS-CLI-TEL      TO   WS-DET1-TELEF.                         
            MOVE WS-CS-CLI-SEX      TO   WS-DET1-SEXO.                          
                                                                                
       2100F-MOVE-DETAIL1. EXIT.                                                
                                                                                
       2110I-MOVE-DETAIL2.                                                      
                                                                                
            MOVE WS-CS-CLI-TDOC     TO   WS-DET2-TIPDOC.                        
            MOVE WS-CS-CLI-NDOC     TO   WS-DET2-NUMDOC.                        
            MOVE WS-CS-CLI-NRO      TO   WS-DET2-NROCLI.                        
            MOVE WS-CS-CLI-NOM      TO   WS-DET2-NOMAPE.                        
            MOVE WS-CS-CLI-FECNAC   TO   WS-LIS-DATE.                           
            MOVE WS-LIS-DATE-DAY    TO   WS-DET2-DAY.                           
            MOVE WS-LIS-DATE-MONTH  TO   WS-DET2-MONTH.                         
            MOVE WS-LIS-DATE-YEAR   TO   WS-DET2-YEAR.                          
            MOVE WS-CS-CLI-DIREC    TO   WS-DET2-DOMIC.                         
            MOVE WS-CS-CLI-LOC      TO   WS-DET2-LOCAL.                         
            MOVE WS-CS-CLI-MAIL     TO   WS-DET2-EMAIL.                         
            MOVE WS-CS-CLI-TEL      TO   WS-DET2-TELEF.                         
            MOVE WS-CS-CLI-SEX      TO   WS-DET2-SEXO.                          
                                                                                
       2110F-MOVE-DETAIL2. EXIT.                                                
                                                                                
       2200I-PRINT-DETAIL1.                                                     
                                                                                
           IF WS-COUNT-LINE1 GREATER THAN 65 THEN                               
              PERFORM 2500I-PRINT-TITLE1 THRU                                   
                      2500F-PRINT-TITLE1                                        
           END-IF.                                                              
                                                                                
           WRITE REG-LISTONE FROM WS-FILLED-BLANK AFTER 1                       
                                                                                
           IF WS-FS-LIST1 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST1                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-LINE1.                                             
                                                                                
           IF WS-COUNT-LINE1 GREATER THAN 65 THEN                               
              PERFORM 2500I-PRINT-TITLE1 THRU                                   
                      2500F-PRINT-TITLE1                                        
           END-IF.                                                              
                                                                                
           WRITE REG-LISTONE FROM WS-DETAIL1-LIS1 AFTER 1                       
                                                                                
           IF WS-FS-LIST1 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST1                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-LINE1.                                             
                                                                                
           IF WS-COUNT-LINE1 GREATER THAN 65 THEN                               
              PERFORM 2500I-PRINT-TITLE1 THRU                                   
                      2500F-PRINT-TITLE1                                        
           END-IF.                                                              
                                                                                
           WRITE REG-LISTONE FROM WS-DETAIL2-LIS1 AFTER 1                       
           IF WS-FS-LIST1 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST1                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-LINE1.                                             
                                                                                
       2200F-PRINT-DETAIL1. EXIT.                                               
                                                                                
                                                                                
       2210I-PRINT-DETAIL2.                                                     
                                                                                
           IF WS-COUNT-LINE2 GREATER THAN 65 THEN                               
              PERFORM 2600I-PRINT-TITLE2 THRU                                   
                      2600F-PRINT-TITLE2                                        
           END-IF.                                                              
                                                                                
           WRITE REG-LISTTWO FROM WS-FILLED-BLANK AFTER 1                       
                                                                                
           IF WS-FS-LIST2 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST2                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-LINE2.                                             
                                                                                
           IF WS-COUNT-LINE2 GREATER THAN 65 THEN                               
              PERFORM 2600I-PRINT-TITLE2 THRU                                   
                      2600F-PRINT-TITLE2                                        
           END-IF.                                                              
                                                                                
           WRITE REG-LISTTWO FROM WS-DETAIL1-LIS2 AFTER 1                       
                                                                                
           IF WS-FS-LIST2 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST2                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-LINE2                                              
                                                                                
           IF WS-COUNT-LINE2 GREATER THAN 65 THEN                               
              PERFORM 2600I-PRINT-TITLE2 THRU                                   
                      2600F-PRINT-TITLE2                                        
           END-IF.                                                              
                                                                                
           WRITE REG-LISTTWO FROM WS-DETAIL2-LIS2 AFTER 1                       
           IF WS-FS-LIST2 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST2                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-LINE2.                                             
                                                                                
       2210F-PRINT-DETAIL2. EXIT.                                               
                                                                                
                                                                                
       2500I-PRINT-TITLE1.                                                      
                                                                                
           MOVE 6 TO WS-COUNT-LINE1.                                            
           MOVE WS-COUNT-PAGE1 TO WS-NRO-PAGE                                   
                                                                                
           WRITE REG-LISTONE FROM WS-FILLED AFTER PAGE                          
                                                                                
           IF WS-FS-LIST1 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST1                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           WRITE REG-LISTONE FROM WS-TITLE-CENTRAL AFTER 1                      
                                                                                
           IF WS-FS-LIST1 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST1                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           WRITE REG-LISTONE FROM WS-TITLE-SECOND AFTER 1                       
                                                                                
           IF WS-FS-LIST1 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST1                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           WRITE REG-LISTONE FROM WS-FILLED AFTER 1                             
                                                                                
           IF WS-FS-LIST1 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST1                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           WRITE REG-LISTONE FROM WS-SUBTITLE1-LIS1 AFTER 1                     
                                                                                
           IF WS-FS-LIST1 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST1                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           WRITE REG-LISTONE FROM WS-SUBTITLE2-LIS1 AFTER 1                     
                                                                                
           IF WS-FS-LIST1 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST1                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-PAGE1.                                             
                                                                                
       2500F-PRINT-TITLE1. EXIT.                                                
                                                                                
                                                                                
       2600I-PRINT-TITLE2.                                                      
                                                                                
           MOVE 6 TO WS-COUNT-LINE2.                                            
           MOVE WS-COUNT-PAGE2 TO WS-NRO-PAGE                                   
                                                                                
           WRITE REG-LISTTWO FROM WS-FILLED AFTER PAGE                          
                                                                                
           IF WS-FS-LIST2 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST2                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           WRITE REG-LISTTWO FROM WS-TITLE-CENTRAL AFTER 1                      
                                                                                
           IF WS-FS-LIST2 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST2                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           WRITE REG-LISTTWO FROM WS-TITLE-SECOND AFTER 1                       
                                                                                
           IF WS-FS-LIST2 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST2                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           WRITE REG-LISTTWO FROM WS-FILLED AFTER 1                             
                                                                                
           IF WS-FS-LIST2 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST2                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           WRITE REG-LISTTWO FROM WS-SUBTITLE1-LIS2 AFTER 1                     
                                                                                
           IF WS-FS-LIST2 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST2                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           WRITE REG-LISTTWO FROM WS-SUBTITLE2-LIS2 AFTER 1                     
                                                                                
           IF WS-FS-LIST2 IS NOT EQUAL TO '00'                                  
              DISPLAY 'ERROR EN EL WRITE LISTADO = ' WS-FS-LIST2                
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
           ADD 1 TO WS-COUNT-PAGE2.                                             
                                                                                
       2600F-PRINT-TITLE2. EXIT.                                                
                                                                                
                                                                                
       9999I-END.                                                               
                                                                                
                                                                                
           CLOSE CUSBYDNI                                                       
                                                                                
           IF WS-FS-LIST1 IS NOT EQUAL '00'                                     
              DISPLAY 'ERROR EN CLOSE LISTADO  = ' WS-FS-LIST1                  
              MOVE 9999 TO RETURN-CODE                                          
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
                                                                                
           CLOSE CUSBYNOM                                                       
                                                                                
           IF WS-FS-LIST2 IS NOT EQUAL '00'                                     
              DISPLAY 'ERROR EN CLOSE LISTADO  = ' WS-FS-LIST2                  
              MOVE 9999 TO RETURN-CODE                                          
              SET WS-EOF TO TRUE                                                
           END-IF.                                                              
                                                                                
                                                                                
       9999F-END. EXIT.                                                         

