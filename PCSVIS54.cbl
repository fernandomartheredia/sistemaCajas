       IDENTIFICATION DIVISION.                                         00010022
       PROGRAM-ID PCSVIS54.                                             00020077
       DATA DIVISION.                                                   00030022
       FILE SECTION.                                                    00040022
       WORKING-STORAGE SECTION.                                         00050022
                                                                        00051076
      ******************************************************************00052076
      * PGM CONSULTA VISITAS SISTEMA CAJAS SEGURIDAD                   *00052179
      * MCVIS54 - S454                                                 *00052277
      ******************************************************************00052376
                                                                        00053076
       01 WS-MENS                 PIC X(72) VALUE SPACES.               00060052
                                                                        00065052
       01 CT-CONSTANTES.                                                00070022
          03 CT-MSGO.                                                   00080022
             05 CT-MNS-01         PIC X(72) VALUE 'CONSULTA VISITAS'.   00090077
             05 CT-MNS-03         PIC X(72) VALUE                       00130077
                                   'ACTUALIZACION VISITAS'.             00140077
             05 CT-MNS-04         PIC X(72) VALUE 'TIPO DOC INVALIDO'.  00150063
             05 CT-MNS-05         PIC X(72) VALUE 'SALIR'.              00170052
             05 CT-MNS-06         PIC X(72) VALUE                       00180059
                                   ' SELECCIONE LA OPCION DESEADA'.     00190058
             05 CT-MNS-09         PIC X(72) VALUE 'TECLA INVALIDA'.     00220022
             05 CT-MNS-EXIT       PIC X(72) VALUE                       00230022
                            'FIN TRANSACCION S454'.                     00240077
                                                                        00270022
                                                                                
      *   03 CT-DATASET           PIC X(08)  VALUE 'RELACCS'.           00730000
      *   03 CT-DATASET-LEN       PIC S9(04) COMP VALUE 80.             00740000
      *   03 CT-DATASET-KEY-LEN   PIC S9(04) COMP  VALUE 016.           00750000
                                                                                
      *   03 CT-DATASET2          PIC X(08)  VALUE 'PERSONA'.           00730000
      *   03 CT-DATASET2-LEN      PIC S9(04) COMP VALUE 160.            00740000
      *   03 CT-DATASET2-KEY-LEN  PIC S9(04) COMP  VALUE 013.           00750000
                                                                                
      *   03 CT-DATASET3          PIC X(08)  VALUE 'VISITAS'.                   
      *   03 CT-DATASET3-LEN      PIC S9(04) COMP VALUE 80.                     
      *   03 CT-DATASET3-KEY-LEN  PIC S9(04) COMP  VALUE 017.                   
                                                                                
                                                                                
                                                                                
       01 WS-VARIABLES.                                                 00280022
          03 WS-MAP-00            PIC X(07)       VALUE 'MCVIS54'.      00290077
          03 WS-MAPSET-00         PIC X(07)       VALUE 'MCVIS54'.      00300077
          03 WS-LONG              PIC S9(04) COMP.                      00330022
          03 WS-ABSTIME           PIC S9(16) COMP VALUE +0.             00340022
          03 WS-FECHA             PIC X(10)       VALUE SPACES.         00350022
          03 WS-SEP-DATE          PIC X           VALUE '/'.            00360022
          03 WS-HORA              PIC X(08)       VALUE SPACES.         00370022
          03 WS-SEP-HOUR          PIC X           VALUE ':'.            00380022
          03 WS-RESP              PIC S9(04) COMP.                      00390022
          03 WS-RESP2             PIC S9(04) COMP.                      00390022
          03 SW-CONFIRMAR         PIC X VALUE 'Y'.                      00400022
          03 WS-NORMAL    PIC X VALUE '*'.                              00410022
          03 WS-ENTER     PIC X VALUE ' '.                              00420022
                                                                        00430022
                                                                                
       01 WS-AUXILIARES.                                                00960000
          03 WS-AUX-TIPDOC        PIC XX VALUE SPACES.                  00970000
          03 WS-AUX-NRODOC        PIC 9(11) VALUE ZEROS.                00980000
          03 WS-AUX-NROCAJ        PIC 9(03) VALUE ZEROS.                01030000
                                                                                
       01 WS-TIP-DOC-VAL.                                               01060000
          03 WS-TIP-DOC           PIC X(02).                            01070000
             88 WS-TIP-DOC-BOOLEAN                   VALUE 'DU'         01080000
                                                           'PA'         01090000
                                                           'PE'.        01100000
                                                                                
       01 WS-DATE.                                                              
          03 WS-DAY               PIC X(02)       VALUE SPACES.                 
          03 FILLER               PIC X(01)       VALUE '-'.                    
          03 WS-MON               PIC X(02)       VALUE SPACES.                 
          03 FILLER               PIC X(01)       VALUE '-'.                    
          03 WS-YEAR              PIC X(04)       VALUE SPACES.                 
                                                                                
       01 WS-TIME.                                                              
          03 WS-HH                PIC X(02)       VALUE SPACES.                 
          03 FILLER               PIC X(01)       VALUE ':'.                    
          03 WS-MM                PIC X(02)       VALUE SPACES.                 
          03 FILLER               PIC X(01)       VALUE ':'.                    
          03 WS-SS                PIC X(02)       VALUE SPACES.                 
                                                                                
       01 WV-DATE-V.                                                            
          03 WV-YEAR              PIC X(4)   VALUE ZEROS.                       
          03 WV-MON               PIC X(2)   VALUE ZEROS.                       
          03 WV-DAY               PIC X(2)   VALUE ZEROS.                       
                                                                                
       01 WV-TIME-V.                                                            
          03 WV-HH-V              PIC X(2)   VALUE SPACES.                      
          03 WV-MM-V              PIC X(2)   VALUE SPACES.                      
          03 WV-SS-V              PIC X(2)   VALUE SPACES.                      
                                                                                
                                                                        00435033
       COPY MCVIS54.                                                    00550077
       COPY DFHBMSCA.                                                   00560027
       COPY DFHAID.                                                     00570022
      *COPY CPPERSON.                                                   00580053
      *COPY CSRELAC.                                                            
      *COPY CSVISIT.                                                            
                                                                                
                                                                                
       01 WS-COMMAREA.                                                  00490022
          03 WS-COMAR-DATA.                                             00500022
             05 WS-COMAR-TIPDOC   PIC X(02).                            00510022
             05 WS-COMAR-NRODOC   PIC 9(11).                            00520022
             05 WS-COMAR-NROCAJ   PIC 9(03).                            00520197
          03 WS-COMAR-DATA2.                                                    
             05 WS-COMAR-TIPDOC2  PIC X(02).                                    
             05 WS-COMAR-NRODOC2  PIC 9(11).                                    
          03 WS-COMAR-DATA3.                                                    
             05 WV-NROCAJA           PIC 9(03)  VALUE ZEROS.                    
             05 WV-FECHA.                                                       
                 07 WV-ANIO          PIC X(4)   VALUE SPACES.                   
                 07 FILLER           PIC X      VALUE '-'.                      
                 07 WV-MES           PIC X(2)   VALUE SPACES.                   
                 07 FILLER           PIC X      VALUE '-'.                      
                 07 WV-DIA           PIC X(2)   VALUE SPACES.                   
             05 WV-HORA-ENTRADA.                                                
                 07 WV-HH            PIC X(2)   VALUE SPACES.                   
                 07 FILLER           PIC X      VALUE ':'.                      
                 07 WV-MM            PIC X(2)   VALUE SPACES.                   
                 07 FILLER           PIC X      VALUE ':'.                      
                 07 WV-SS            PIC X(2)   VALUE SPACES.                   
          03 FLAG-VAL                PIC X.                             00521096
             88 VAL-OK                      VALUE 'Y'.                  00522096
             88 VAL-NOT-OK                  VALUE 'N'.                  00523096
          03 FLAG-FIN                PIC X.                             00525096
             88 WS-FIN                      VALUE 'Y'.                  00526096
             88 WS-NO-FIN                   VALUE 'N'.                  00527096
          03 FLAG-TECLA              PIC X.                                     
             88 WS-E                        VALUE 'E'.                          
             88 WS-S                        VALUE 'S'.                          
          03 FILLER               PIC X(11).                            00530097
                                                                                
      ************** VARIABLES PARA ACCESO DB2 *************************        
                                                                                
       01  WS-RELA.                                                             
           03  NOV-TIP-NOV            PIC X.                                    
      * NOV-TIPO-NOVEDAD = A ALTA; B BAJA; M MODIFICACION                       
           03  NOV-KEY-REL.                                                     
              05  NOV-TDOC            PIC X(02).                                
      * NOV-TIP-DOC = 'DU' 'PA' 'PE'                                            
              05  NOV-NDOC            PIC S9(11)V USAGE COMP-3.                 
              05  NOV-NCAJA           PIC S9(3)V  USAGE COMP-3.                 
                                                                                
           03  NOV-NCTA               PIC S9(5)V  USAGE COMP-3.                 
           03  NOV-AUTORIZADO.                                                  
              05  NOV-ATDOC           PIC X(02).                                
              05  NOV-ANDOC           PIC S9(11)V USAGE COMP-3.                 
      * SI ES IGUAL A ESPACIOS IMPLICA QUE NO HAY AUT PARA DAR DE ALTA          
                                                                                
           03  NOV-BONIF              PIC 9(03).                                
           03  NOV-DATE               PIC 9(08).                                
                                                                                
       01 WS-NROCAJA             PIC S9(3)V  USAGE COMP-3.                      
       01 WS-TIPDOC              PIC X(2).                                      
       01 WS-NRODOC              PIC S9(11)V USAGE COMP-3.                      
       01 WS-AUT-TDOC            PIC X(2).                                      
       01 WS-AUT-NDOC            PIC S9(11)V USAGE COMP-3.                      
       01 WS-BONIF               PIC S9(3)V  USAGE COMP-3.                      
       01 WS-NROCUENTA           PIC S9(5)V  USAGE COMP-3.                      
                                                                                
      * VARIABLE PARA CONTROLAR SQLCODE                                         
       77  WS-SQLCODE    PIC +++999 USAGE DISPLAY VALUE ZEROS.                  
                                                                                
      ******************************************************************        
      *                                                                *        
      * SQL EMBEBIDO - ACCESO A TABLAS DB2 - CURSOR                    *        
      *                                                                *        
      ******************************************************************        
                                                                                
            EXEC SQL                                                            
              INCLUDE SQLCA                                                     
            END-EXEC.                                                           
                                                                                
            EXEC SQL                                                            
              INCLUDE CSATENC                                                   
            END-EXEC.                                                           
                                                                                
            EXEC SQL                                                            
              INCLUDE CSALTER                                                   
            END-EXEC.                                                           
                                                                                
            EXEC SQL                                                            
              INCLUDE CSCLI                                                     
            END-EXEC.                                                           
                                                                                
                                                                                
       LINKAGE SECTION.                                                 00620053
                                                                        00630053
         01 DFHCOMMAREA PIC X(60).                                      00631077
                                                                        00639453
       PROCEDURE DIVISION.                                              00640058
       MAIN-PROGRAM.                                                    00650022
                                                                        00660022
           PERFORM 1000-I-INICIO THRU 1000-F-INICIO.                    00670022
                                                                        00680022
           PERFORM 2000-I-PROCESO THRU 2000-F-PROCESO.                  00690022
                                                                        00690156
           PERFORM 9999-I-FINAL   THRU 9999-F-FINAL.                    00691056
                                                                        00692069
       F-MAIN-PROGRAM. GOBACK.                                          00700069
                                                                        00720022
       1000-I-INICIO.                                                   00730022
                                                                        00740022
           MOVE DFHCOMMAREA TO WS-COMMAREA.                             00750071
                                                                        00760022
           IF EIBCALEN = 0                                              00770075
               SET VAL-NOT-OK TO TRUE                                           
               SET WS-NO-FIN  TO TRUE                                           
               MOVE LENGTH OF MCVIS54O TO WS-LONG                       00780077
               MOVE LOW-VALUE TO MCVIS54O                               00790077
               PERFORM 7000-I-TIME THRU 7000-F-TIME                     00810022
               MOVE CT-MNS-06 TO MSGO                                   00820059
               EXEC CICS                                                00830022
                    SEND MAP (WS-MAP-00)                                00840022
                         MAPSET (WS-MAPSET-00)                          00850022
                         FROM (MCVIS54O)                                00860077
                         LENGTH (WS-LONG)                               00870022
                         ERASE                                          00880022
                         FREEKB                                         00890022
               END-EXEC.                                                00900022
       1000-F-INICIO. EXIT.                                             00910022
                                                                        00920022
       2000-I-PROCESO.                                                  00930022
                                                                        00940022
               EXEC CICS                                                00960073
                    RECEIVE MAP    (WS-MAP-00)                          00970073
                            MAPSET (WS-MAPSET-00)                       00980073
                            INTO   (MCVIS54I)                           00990077
                            RESP   (WS-RESP)                            01000073
               END-EXEC                                                 01010073
               PERFORM 2500-I-PULSAR-TECLA THRU 2500-F-PULSAR-TECLA.    01030022
                                                                        01040022
       2000-F-PROCESO. EXIT.                                            01050022
                                                                        01060022
                                                                        01070022
                                                                        01080022
       2500-I-PULSAR-TECLA.                                             01090022
                                                                        01100022
             EVALUATE EIBAID                                            01110022
                                                                        01120022
               WHEN DFHENTER                                            01152079
                 IF EIBCALEN = 0                                                
                    MOVE 'TECLA INVALIDA' TO MSGO OF MCVIS54O                   
                 ELSE                                                           
                    IF WS-E                                                     
                       PERFORM 3000-I-ENTER THRU 3000-F-ENTER           01153079
                    ELSE                                                        
                       IF WS-S                                                  
                          PERFORM 3100-I-ENTER THRU 3100-F-ENTER                
                       END-IF                                           01154052
                    END-IF                                              01154052
                 END-IF                                                 01154052
                                                                                
               WHEN DFHPF3                                              01160022
                 PERFORM 3300-I-PF3 THRU 3300-F-PF3                     01170052
                                                                        01180022
               WHEN DFHPF5                                              01160022
                 PERFORM 3500-I-PF5 THRU 3500-F-PF5                     01170052
                                                                                
               WHEN DFHPF7                                              01160022
                 PERFORM 3700-I-PF7 THRU 3700-F-PF7                     01170052
                                                                                
               WHEN DFHPF10                                             01160022
                 PERFORM 3900-I-PF10 THRU 3900-F-PF10                   01170052
                                                                        01180022
               WHEN DFHPF12                                             01190022
                 PERFORM 9000-I-PF12 THRU 9000-F-PF12                   01200022
                                                                        01201046
               WHEN OTHER                                               01210022
                 MOVE LENGTH OF MCVIS54O TO WS-LONG                     01211077
                 MOVE LOW-VALUE TO MCVIS54O                             01212077
                 MOVE CT-MNS-09 TO MSGO                                 01220055
                 PERFORM 7000-I-TIME THRU 7000-F-TIME                   01230022
                 EXEC CICS                                              01240022
                      SEND MAP    (WS-MAP-00)                           01250022
                        MAPSET (WS-MAPSET-00)                           01260022
                        FROM   (MCVIS54O)                               01270077
                        LENGTH (WS-LONG)                                01280022
                        ERASE                                           01290022
                 END-EXEC                                               01300022
             END-EVALUATE.                                              01310022
                                                                        01320022
       2500-F-PULSAR-TECLA. EXIT.                                       01330022
                                                                        01800022
                                                                        01800152
       3000-I-ENTER.                                                    01801079
                                                                        01803777
      * VALIDACION TIPDOC, NRODOC Y NROCAJA *                           01803880
           MOVE LENGTH OF MCVIS54O TO WS-LONG                           01803980
           PERFORM 7000-I-TIME THRU 7000-F-TIME                         01804080
                                                                        01804180
           MOVE TIPDOCI OF MCVIS54I TO WS-TIP-DOC                       01804280
           IF NOT WS-TIP-DOC-BOOLEAN                                    01804380
              MOVE CT-MNS-04 TO MSGO OF MCVIS54O                        01804480
              SET VAL-NOT-OK TO TRUE                                            
              MOVE -1 TO TIPDOCL                                        01804880
           ELSE                                                         01804980
              IF NUMDOCI OF MCVIS54I NOT NUMERIC OR                     01805080
                 NUMDOCI OF MCVIS54I = ZEROS                            01805180
                 MOVE CT-MNS-05 TO MSGO OF MCVIS54O                     01805280
                 SET VAL-NOT-OK TO TRUE                                         
                 MOVE -1 TO NUMDOCL                                     01805380
              ELSE                                                      01805480
                 IF NROCAJI NOT NUMERIC OR                                      
                    NROCAJI = LOW-VALUE OR                                      
                    NROCAJI = ZEROS                                             
                    MOVE 'NROCAJA INVALIDO' TO MSGO OF MCVIS54O                 
                    SET VAL-NOT-OK TO TRUE                                      
                    MOVE -1 TO NROCAJL                                  01805380
                 ELSE                                                           
      *             MOVE TIPDOCI OF MCVIS54I TO WS-COMAR-TIPDOC2        01805580
      *             MOVE NUMDOCI OF MCVIS54I TO WS-COMAR-NRODOC2        01805680
                    MOVE TIPDOCI OF MCVIS54I TO WS-CS-CLI-TDOC                  
                    MOVE NUMDOCI OF MCVIS54I TO WS-CS-CLI-NDOC                  
      *                  READ DATASET (CT-DATASET2)                     01805880
      *                       RIDFLD (WS-COMAR-DATA2)                   01805980
      *                       INTO (REG-PERSONA)                        01806080
      *                       LENGTH (CT-DATASET2-LEN)                  01806180
      *                      EQUAL                                      01806280
      *                        RESP (WS-RESP)                           01806380
      *                        RESP2 (WS-RESP2)                         01806480
      *             END-EXEC                                            01806580
      *             EVALUATE WS-RESP                                    01806680
      *             WHEN DFHRESP(NORMAL)                                01806780
      *                   PERFORM 4000-I-VALIDACION                     01806880
      *                           THRU 4000-F-VALIDACION                01806980
                                                                        01807080
      *             WHEN DFHRESP(NOTFND)                                01807180
      * CLIENTE NO EXISTENTE, MOVER TIPDOC Y NUMDOC *                   01807280
                                                                        01807580
      *                   MOVE CT-MNS-03  TO  MSGO OF MCVIS54O          01807680
      *                   MOVE TIPDOCI OF MCVIS54I TO WS-AUX-TIPDOC     01807780
      *                   MOVE NUMDOCI OF MCVIS54I TO WS-AUX-NRODOC     01807880
      *                   MOVE WS-AUX-TIPDOC TO TIPDOCO OF MCVIS54O     01807980
      *                   MOVE WS-AUX-NRODOC TO NUMDOCO OF MCVIS54O     01808080
      *                   MOVE -1 TO TIPDOCL                            01808180
                                                                        01808280
                                                                        01808380
      *             WHEN OTHER                                          01808480
      *                 MOVE 'ERROR ARCHIVO PERSONA' TO MSGO OF MCVIS54O01808580
      *                 MOVE WS-RESP TO RESPO                           01808680
      *                 MOVE WS-RESP2 TO RESP2O                                 
                                                                                
      *             END-EVALUATE                                        01808780
                                                                                
           EXEC SQL                                                             
                                                                                
             SELECT  CS_CLI_TDOC,CS_CLI_NDOC                                    
                                                                                
             INTO :WS-CS-CLI-TDOC,                                              
                  :WS-CS-CLI-NDOC                                               
                                                                                
             FROM ALU0054.CSCLIENT                                              
             WHERE CS_CLI_TDOC = :WS-CS-CLI-TDOC AND                            
                   CS_CLI_NDOC = :WS-CS-CLI-NDOC                                
                                                                                
           END-EXEC                                                             
                                                                                
           EVALUATE TRUE                                                        
                                                                                
           WHEN SQLCODE EQUAL ZEROS                                             
                                                                                
      *          SET WS-FOUND TO TRUE                                           
                 PERFORM 4000-I-VALIDACION                                      
                    THRU 4000-F-VALIDACION                                      
                                                                                
           WHEN SQLCODE EQUAL +100                                              
                                                                                
      *          SET WS-NOT-FOUND TO TRUE                                       
      *          DISPLAY 'NO SE HALLO EL CLIENTE ' WS-TIPDOC WS-NRODOC          
                 MOVE CT-MNS-03  TO  MSGO OF MCVIS54O                           
                 MOVE TIPDOCI OF MCVIS54I TO WS-AUX-TIPDOC                      
                 MOVE NUMDOCI OF MCVIS54I TO WS-AUX-NRODOC                      
                 MOVE WS-AUX-TIPDOC TO TIPDOCO OF MCVIS54O                      
                 MOVE WS-AUX-NRODOC TO NUMDOCO OF MCVIS54O                      
                 MOVE -1 TO TIPDOCL                                             
                                                                                
           WHEN OTHER                                                           
                                                                                
                MOVE SQLCODE  TO WS-SQLCODE                                     
      *           DISPLAY 'ERROR SEARCH CLIENTE '   WS-SQLCODE                  
      *          SET WS-EOF TO TRUE                                             
                 MOVE WS-SQLCODE TO MSGO OF MCVIS54O                            
                                                                                
           END-EVALUATE                                                         
                 END-IF                                                 01808880
              END-IF                                                    01808880
           END-IF                                                       01808980
                                                                        01809080
           EXEC CICS                                                    01809180
              SEND MAP    (WS-MAP-00)                                   01809280
              MAPSET (WS-MAPSET-00)                                     01809380
              FROM   (MCVIS54O)                                         01809480
              LENGTH (WS-LONG)                                          01809580
           END-EXEC.                                                    01809680
                                                                        01809779
                                                                        01809879
       3000-F-ENTER. EXIT.                                              01809979
                                                                                
                                                                                
       3100-I-ENTER.                                                            
                                                                                
           MOVE LENGTH OF MCVIS54O TO WS-LONG                           01803980
           PERFORM 7000-I-TIME THRU 7000-F-TIME                         01804080
                                                                        01804180
           MOVE TIPDOCI OF MCVIS54I TO WS-TIP-DOC                       01804280
           IF NOT WS-TIP-DOC-BOOLEAN                                    01804380
              MOVE CT-MNS-04 TO MSGO OF MCVIS54O                        01804480
              SET VAL-NOT-OK TO TRUE                                            
              MOVE -1 TO TIPDOCL                                        01804880
           ELSE                                                         01804980
              IF NUMDOCI OF MCVIS54I NOT NUMERIC OR                     01805080
                 NUMDOCI OF MCVIS54I = ZEROS                            01805180
                 MOVE CT-MNS-05 TO MSGO OF MCVIS54O                     01805280
                 SET VAL-NOT-OK TO TRUE                                         
                 MOVE -1 TO NUMDOCL                                     01805380
              ELSE                                                      01805480
                 IF NROCAJI NOT NUMERIC OR                                      
                    NROCAJI = LOW-VALUE OR                                      
                    NROCAJI = ZEROS                                             
                    MOVE 'NROCAJA INVALIDO' TO MSGO OF MCVIS54O                 
                    SET VAL-NOT-OK TO TRUE                                      
                    MOVE -1 TO NROCAJL                                  01805380
                 ELSE                                                           
      *             MOVE TIPDOCI OF MCVIS54I TO WS-COMAR-TIPDOC2        01805580
      *             MOVE NUMDOCI OF MCVIS54I TO WS-COMAR-NRODOC2        01805680
      *             MOVE TIPDOCI OF MCVIS54I TO WS-TIP-DOC                      
      *             MOVE NUMDOCI OF MCVIS54I TO WS-NRO-DOC                      
                    MOVE TIPDOCI OF MCVIS54I TO WS-CS-CLI-TDOC                  
                    MOVE NUMDOCI OF MCVIS54I TO WS-CS-CLI-NDOC                  
      *             EXEC CICS                                           01805780
      *                  READ DATASET (CT-DATASET2)                     01805880
      *                       RIDFLD (WS-COMAR-DATA2)                   01805980
      *                       INTO (REG-PERSONA)                        01806080
      *                       LENGTH (CT-DATASET2-LEN)                  01806180
      *                       EQUAL                                     01806280
      *                       RESP (WS-RESP)                            01806380
      *                       RESP2 (WS-RESP2)                          01806480
      *             END-EXEC                                            01806580
      *             EVALUATE WS-RESP                                    01806680
      *             WHEN DFHRESP(NORMAL)                                01806780
      *                   PERFORM 6000-I-BUSCAR                         01806880
      *                           THRU 6000-F-BUSCAR                    01806980
                                                                        01807080
      *             WHEN DFHRESP(NOTFND)                                01807180
      * CLIENTE NO EXISTENTE, MOVER TIPDOC Y NUMDOC *                   01807280
                                                                        01807580
      *                   MOVE CT-MNS-03  TO  MSGO OF MCVIS54O          01807680
      *                   MOVE TIPDOCI OF MCVIS54I TO WS-AUX-TIPDOC     01807780
      *                   MOVE NUMDOCI OF MCVIS54I TO WS-AUX-NRODOC     01807880
      *                   MOVE WS-AUX-TIPDOC TO TIPDOCO OF MCVIS54O     01807980
      *                   MOVE WS-AUX-NRODOC TO NUMDOCO OF MCVIS54O     01808080
      *                   MOVE -1 TO TIPDOCL                            01808180
                                                                        01808280
                                                                        01808380
      *             WHEN OTHER                                          01808480
      *                 MOVE 'ERROR ARCHIVO PERSONA' TO MSGO OF MCVIS54O01808580
      *                 MOVE WS-RESP TO RESPO                           01808680
      *                 MOVE WS-RESP2 TO RESP2O                                 
                                                                                
      *             END-EVALUATE                                        01808780
                                                                                
           EXEC SQL                                                             
                                                                                
             SELECT  CS_CLI_TDOC,CS_CLI_NDOC                                    
                                                                                
             INTO :WS-CS-CLI-TDOC,                                              
                  :WS-CS-CLI-NDOC                                               
                                                                                
             FROM ALU0054.CSCLIENT                                              
             WHERE CS_CLI_TDOC = :WS-CS-CLI-TDOC  AND                           
                   CS_CLI_NDOC = :WS-CS-CLI-NDOC                                
                                                                                
           END-EXEC                                                             
                                                                                
           EVALUATE TRUE                                                        
                                                                                
           WHEN SQLCODE EQUAL ZEROS                                             
                                                                                
      *          SET WS-FOUND TO TRUE                                           
                 PERFORM 6000-I-BUSCAR                                          
                    THRU 6000-F-BUSCAR                                          
                                                                                
           WHEN SQLCODE EQUAL +100                                              
                                                                                
      *          SET WS-NOT-FOUND TO TRUE                                       
      *          DISPLAY 'NO SE HALLO EL CLIENTE ' WS-TIPDOC WS-NRODOC          
                 MOVE CT-MNS-03  TO  MSGO OF MCVIS54O                           
                 MOVE TIPDOCI OF MCVIS54I TO WS-AUX-TIPDOC                      
                 MOVE NUMDOCI OF MCVIS54I TO WS-AUX-NRODOC                      
                 MOVE WS-AUX-TIPDOC TO TIPDOCO OF MCVIS54O                      
                 MOVE WS-AUX-NRODOC TO NUMDOCO OF MCVIS54O                      
                 MOVE -1 TO TIPDOCL                                             
                                                                                
           WHEN OTHER                                                           
                                                                                
                MOVE SQLCODE  TO WS-SQLCODE                                     
      *           DISPLAY 'ERROR SEARCH CLIENTE '   WS-SQLCODE                  
      *          SET WS-EOF TO TRUE                                             
                 MOVE WS-SQLCODE TO MSGO OF MCVIS54O                            
                                                                                
           END-EVALUATE                                                         
                 END-IF                                                 01808880
              END-IF                                                    01808880
           END-IF                                                       01808980
                                                                        01809080
           EXEC CICS                                                    01809180
              SEND MAP    (WS-MAP-00)                                   01809280
              MAPSET (WS-MAPSET-00)                                     01809380
              FROM   (MCVIS54O)                                         01809480
              LENGTH (WS-LONG)                                          01809580
           END-EXEC.                                                    01809680
                                                                                
       3100-F-ENTER. EXIT.                                                      
                                                                        01810052
                                                                        01810179
       3300-I-PF3.                                                      01810263
                                                                        01810364
           SET VAL-NOT-OK TO TRUE                                               
           MOVE LOW-VALUE TO MCVIS54O                                   01810480
           PERFORM 7000-I-TIME THRU 7000-F-TIME                         01810579
           EXEC CICS                                                    01810679
               SEND MAP    (WS-MAP-00)                                  01810779
               MAPSET (WS-MAPSET-00)                                    01810879
               FROM   (MCVIS54O)                                        01810980
               LENGTH (WS-LONG)                                         01811079
               ERASE                                                    01811179
           END-EXEC.                                                    01811279
                                                                        01811352
       3300-F-PF3. EXIT.                                                01812063
                                                                        01820052
                                                                                
       3500-I-PF5.                                                              
                                                                                
      * SETEO FLAG PARA QUE AL PRESIONAR ENTER INVOQUE 3000-I-ENTER *           
      * MODIFICO ATRIBUTOS DEL MAPA EN 3550-ATTR-PF5 Y LO ENVIO *               
                                                                                
           SET WS-E TO TRUE                                                     
                                                                                
           MOVE LENGTH OF MCVIS54O TO WS-LONG                                   
           PERFORM 3550-I-ATTR-PF5 THRU 3550-F-ATTR-PF5                         
           PERFORM 7000-I-TIME     THRU 7000-F-TIME                             
           PERFORM 8000-I-DATE     THRU 8000-F-DATE                             
           EXEC CICS                                                            
               SEND MAP    (WS-MAP-00)                                          
               MAPSET (WS-MAPSET-00)                                            
               FROM   (MCVIS54O)                                                
               LENGTH (WS-LONG)                                                 
               ERASE                                                            
           END-EXEC.                                                            
                                                                                
                                                                                
       3500-F-PF5. EXIT.                                                        
                                                                                
       3550-I-ATTR-PF5.                                                         
                                                                                
      * ATRIBUTOS PARA MOSTRAR/OCULTAR CAMPOS EN MAPA CUANDO SE QUIERE          
      * GRABAR UNA ENTRADA                                                      
                                                                                
           MOVE DFHPROTN TO PF5A.                                               
           MOVE DFHPROTN TO PF7A.                                               
                                                                                
           MOVE DFHPROTI TO LTIPDOA.                                            
           MOVE DFHUNIMD TO TIPDOCA.                                            
           MOVE DFHPROTI TO LNUMDOA.                                            
           MOVE DFHUNIMD TO NUMDOCA.                                            
           MOVE DFHPROTI TO LNROCAA.                                            
           MOVE DFHUNIMD TO NROCAJA.                                            
           MOVE DFHPROTI TO LTITA.                                              
           MOVE DFHUNIMD TO TITA.                                               
           MOVE DFHPROTI TO LFECINA.                                            
           MOVE DFHPROTI TO DIAINGA.                                            
           MOVE DFHPROTI TO MESINGA.                                            
           MOVE DFHPROTI TO ANIINGA.                                            
           MOVE DFHPROTI TO LHORINA.                                            
           MOVE DFHPROTI TO HORINGA.                                            
           MOVE DFHPROTI TO MININGA.                                            
           MOVE DFHPROTI TO SEGINGA.                                            
           MOVE DFHPROTI TO SEP01A.                                             
           MOVE DFHPROTI TO SEP02A.                                             
           MOVE DFHPROTI TO SEP03A.                                             
           MOVE DFHPROTI TO SEP04A.                                             
           MOVE DFHPROTI TO SEP05A.                                             
           MOVE DFHPROTI TO SEP06A.                                             
           MOVE DFHPROTI TO SEP07A.                                             
           MOVE DFHPROTI TO SEP08A.                                             
       3550-F-ATTR-PF5. EXIT.                                                   
                                                                                
                                                                                
       3700-I-PF7.                                                              
                                                                                
      * SETEO FLAG PARA QUE AL PRESIONAR ENTER INVOQUE 3100-I-ENTER *           
      * CAMBIO ATRIBUTOS DEL MAPA EN 3750-I-ATTR-PF7 Y HAGO SEND *              
                                                                                
           SET WS-S TO TRUE                                                     
                                                                                
           MOVE LENGTH OF MCVIS54O TO WS-LONG                                   
           PERFORM 3750-I-ATTR-PF7 THRU 3750-F-ATTR-PF7                         
           PERFORM 7000-I-TIME THRU 7000-F-TIME                                 
           PERFORM 8500-I-DATE-S THRU 8500-F-DATE-S                             
           MOVE -1 TO NROCAJL                                                   
           MOVE 'INGRESE NUMERO DE CAJA' TO MSGO OF MCVIS54O                    
           EXEC CICS                                                            
               SEND MAP    (WS-MAP-00)                                          
               MAPSET (WS-MAPSET-00)                                            
               FROM   (MCVIS54O)                                                
               LENGTH (WS-LONG)                                                 
               ERASE                                                            
           END-EXEC.                                                            
                                                                                
       3700-F-PF7. EXIT.                                                        
                                                                                
       3750-I-ATTR-PF7.                                                         
                                                                                
      * ATRIBUTOS PARA MOSTRAR/OCULTAR CAMPOS EN MAPA CUANDO SE QUIERE          
      * GRABAR UNA SALIDA                                                       
                                                                                
           MOVE DFHPROTN TO PF5A.                                               
           MOVE DFHPROTN TO PF7A.                                               
                                                                                
           MOVE DFHPROTI TO LTIPDOA.                                            
           MOVE DFHUNIMD TO TIPDOCA.                                            
           MOVE DFHPROTI TO LNUMDOA.                                            
           MOVE DFHUNIMD TO NUMDOCA.                                            
           MOVE DFHPROTI TO LNROCAA.                                            
           MOVE DFHUNIMD TO NROCAJA.                                            
           MOVE DFHPROTI TO LTITA.                                              
           MOVE DFHPROTI TO TITA.                                               
           MOVE DFHPROTI TO LFECINA.                                            
           MOVE DFHPROTI TO DIAINGA.                                            
           MOVE DFHPROTI TO MESINGA.                                            
           MOVE DFHPROTI TO ANIINGA.                                            
           MOVE DFHPROTI TO LHORINA.                                            
           MOVE DFHPROTI TO HORINGA.                                            
           MOVE DFHPROTI TO MININGA.                                            
           MOVE DFHPROTI TO SEGINGA.                                            
                                                                                
           MOVE DFHPROTI TO LFESALA.                                            
           MOVE DFHPROTI TO DIASALA.                                            
           MOVE DFHPROTI TO MESSALA.                                            
           MOVE DFHPROTI TO ANISALA.                                            
           MOVE DFHPROTI TO LHOSALA.                                            
           MOVE DFHPROTI TO HORSALA.                                            
           MOVE DFHPROTI TO MINSALA.                                            
           MOVE DFHPROTI TO SEGSALA.                                            
                                                                                
                                                                                
       3750-F-ATTR-PF7. EXIT.                                                   
                                                                                
       3900-I-PF10.                                                             
                                                                                
           PERFORM 6500-I-REWRITE                                               
                   THRU 6500-F-REWRITE                                          
                                                                                
           PERFORM 3750-I-ATTR-PF7 THRU 3750-F-ATTR-PF7                         
           PERFORM 7000-I-TIME     THRU 7000-F-TIME                             
                                                                                
           EXEC CICS                                                            
               SEND MAP    (WS-MAP-00)                                          
               MAPSET (WS-MAPSET-00)                                            
               FROM   (MCVIS54O)                                                
               LENGTH (WS-LONG)                                                 
               ERASE                                                            
           END-EXEC.                                                            
                                                                                
                                                                                
       3900-F-PF10. EXIT.                                                       
                                                                                
                                                                                
       4000-I-VALIDACION.                                               02890000
      * VALIDACION RELACION *                                           02920000
                                                                                
           SET VAL-OK TO TRUE                                           02910000
                                                                                
           EVALUATE TITI                                                        
           WHEN 'T'                                                             
              PERFORM 4100-I-REL-TIT                                            
                 THRU 4100-F-REL-TIT                                            
                                                                                
           WHEN 'A'                                                             
              PERFORM 4200-I-REL-AUT                                            
                 THRU 4200-F-REL-AUT                                            
                                                                                
           WHEN OTHER                                                           
              MOVE 'TITULARIDAD INVALIDA' TO MSGO OF MCVIS54O                   
              SET VAL-NOT-OK TO TRUE                                            
                                                                                
           END-EVALUATE.                                                        
                                                                                
           IF VAL-OK                                                            
              PERFORM 5000-I-WRITE                                              
                      THRU 5000-F-WRITE                                         
           END-IF.                                                              
                                                                                
       4000-F-VALIDACION. EXIT.                                         02890000
                                                                                
                                                                                
       4100-I-REL-TIT.                                                  01950052
                                                                                
           MOVE TIPDOCI TO AL-CS-TIP-DOC                                        
           MOVE NUMDOCI TO AL-CS-NRO-DOC                                        
           MOVE NROCAJI TO AL-CS-NRO-CAJA                                       
                                                                                
      *    EXEC CICS                                                            
      *         READ DATASET (CT-DATASET)                                       
      *              RIDFLD (WS-COMAR-DATA)                                     
      *              INTO (CR-RELA)                                             
      *              LENGTH (CT-DATASET-LEN)                                    
      *              EQUAL                                                      
      *              RESP (WS-RESP)                                             
      *              RESP2 (WS-RESP2)                                           
      *    END-EXEC.                                                            
                                                                                
      *    EVALUATE WS-RESP                                                     
      *    WHEN DFHRESP(NORMAL)                                                 
      *          CONTINUE                                                       
                                                                                
      *    WHEN DFHRESP(NOTFND)                                                 
      *         MOVE 'RELACION INEXISTENTE' TO MSGO OF MCVIS54O                 
      *         SET VAL-NOT-OK TO TRUE                                          
      *                                                                         
      *    WHEN OTHER                                                           
      *         MOVE 'PROBLEMA CON ARCHIVO RELACCS' TO MSGO OF MCVIS54O         
      *         SET VAL-NOT-OK TO TRUE                                          
                                                                                
      *    END-EVALUATE.                                                        
                                                                                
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
             WHERE CS_TIP_DOC   = :AL-CS-TIP-DOC  AND                           
                   CS_NRO_DOC   = :AL-CS-NRO-DOC  AND                           
                   CS_NRO_CAJA  = :AL-CS-NRO-CAJA                               
                                                                                
           END-EXEC.                                                            
                                                                                
           MOVE SQLCODE  TO WS-SQLCODE                                          
                                                                                
           EVALUATE TRUE                                                        
                                                                                
           WHEN SQLCODE EQUAL ZEROS                                             
                                                                                
      *              SET WS-FOUND TO TRUE                                       
                CONTINUE                                                        
                                                                                
             WHEN SQLCODE EQUAL +100                                            
                                                                                
      *        SET WS-NOT-FOUND TO TRUE                                         
                                                                                
      *         DISPLAY 'RELACION NO ENCONTRADA '                               
               MOVE 'RELACION INEXISTENTE' TO MSGO OF MCVIS54O                  
               SET VAL-NOT-OK TO TRUE                                           
                                                                                
           WHEN OTHER                                                           
                                                                                
      *          MOVE SQLCODE  TO WS-SQLCODE                                    
      *          DISPLAY 'ERROR SEARCH RELACION         = ' WS-SQLCODE          
      *          SET WS-EOF TO TRUE                                             
                 MOVE 'PROBLEMA CON TABLA CSALTER' TO MSGO OF MCVIS54O          
                                                                                
                 SET VAL-NOT-OK TO TRUE                                         
                                                                                
            END-EVALUATE.                                                       
                                                                                
       4100-F-REL-TIT. EXIT.                                            01950052
                                                                                
                                                                                
       4200-I-REL-AUT.                                                  01950052
                                                                                
           SET  WS-NO-FIN TO TRUE                                               
           MOVE LOW-VALUE TO WS-COMAR-DATA                                      
           MOVE TIPDOCI   TO AL-CS-TIP-DOC                                      
           MOVE NUMDOCI   TO AL-CS-NRO-DOC                                      
           MOVE NROCAJI   TO AL-CS-NRO-CAJA                                     
                                                                                
                                                                                
      *    EXEC CICS STARTBR                                                    
      *              FILE          (CT-DATASET)                                 
      *              RIDFLD        (WS-COMAR-DATA)                              
      *              KEYLENGTH     (CT-DATASET-KEY-LEN)                         
      *              GTEQ                                                       
      *              RESP          (WS-RESP)                                    
      *              RESP2         (WS-RESP2)                                   
      *    END-EXEC                                                             
                                                                                
      *    IF WS-RESP = DFHRESP(NOTFND)                                         
      *       MOVE 'CLIENTE NO ES AUTORIZADO DE LA CAJA'                        
      *                                           TO MSGO OF MCVIS54O           
      *       SET VAL-NOT-OK TO TRUE                                            
                                                                                
      *    ELSE                                                                 
      *       PERFORM UNTIL WS-FIN                                              
      *        EXEC CICS   READNEXT                                             
      *                    FILE          (CT-DATASET)                           
      *                    INTO          (CR-RELA)                              
      *                    LENGTH        (CT-DATASET-LEN)                       
      *                    RIDFLD        (WS-COMAR-DATA)                        
      *                    RESP          (WS-RESP)                              
      *                    RESP2         (WS-RESP2)                             
      *        END-EXEC                                                         
      *        EVALUATE WS-RESP                                                 
      *        WHEN DFHRESP(NORMAL)                                             
      *             IF CR-NRO-CAJA = NROCAJI                                    
      *                IF CR-AUT-TDOC = TIPDOCI                                 
      *                   IF CR-AUT-NDOC = NUMDOCI                              
      *                      SET WS-FIN TO TRUE                                 
      *                   END-IF                                                
      *                END-IF                                                   
      *             END-IF                                                      
      *                                                                         
      *        WHEN DFHRESP(ENDFILE)                                            
      *             MOVE                                                        
      *     'CLIENTE NO ES AUTORIZADO DE LA CAJA' TO MSGO OF MCVIS54O           
      *             SET WS-FIN TO TRUE                                          
      *             SET VAL-NOT-OK TO TRUE                                      
      *                                                                         
      *        WHEN OTHER                                                       
      *             MOVE 'ERROR READ NEXT' TO MSGO OF MCVIS54O                  
      *             MOVE WS-RESP TO RESPO                                       
      *             MOVE WS-RESP2 TO RESP2O                                     
      *             SET VAL-NOT-OK TO TRUE                                      
                                                                                
      *        END-EVALUATE                                                     
      *       END-PERFORM                                                       
                                                                                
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
             WHERE CS_TIP_DOC_AUT = :AL-CS-TIP-DOC AND                          
                   CS_NRO_DOC_AUT = :AL-CS-NRO-DOC AND                          
                   CS_NRO_CAJA    = :AL-CS-NRO-CAJA                             
                                                                                
           END-EXEC.                                                            
                                                                                
              EVALUATE SQLCODE                                                  
                                                                                
               WHEN 0                                                           
                  SET WS-FIN TO TRUE                                            
               WHEN 100                                                         
                  MOVE 'CLIENTE NO ES AUTORIZADO DE LA CAJA' TO MSGO            
                  SET WS-FIN TO TRUE                                            
                  SET VAL-NOT-OK TO TRUE                                        
               WHEN OTHER                                                       
                 MOVE 'PROBLEMA CON TABLA CSALTER' TO MSGO OF MCVIS54O          
                 SET VAL-NOT-OK TO TRUE                                         
                                                                                
                END-EVALUATE.                                                   
                                                                                
                                                                                
      *       EXEC CICS                                                         
      *            ENDBR DATASET (CT-DATASET)                                   
      *       END-EXEC                                                          
                                                                                
       4200-F-REL-AUT. EXIT.                                            01950052
                                                                                
                                                                                
       5000-I-WRITE.                                                            
                                                                                
      * MUEVO LA KEY *                                                          
           MOVE LOW-VALUE      TO WS-COMAR-DATA3                                
           MOVE NROCAJI        TO WV-NROCAJA                                    
           MOVE WS-DAY         TO WV-DIA                                        
           MOVE WS-MON         TO WV-MES                                        
           MOVE WS-YEAR        TO WV-ANIO                                       
           MOVE WS-HH          TO WV-HH                                         
           MOVE WS-MM          TO WV-MM                                         
           MOVE WS-SS          TO WV-SS                                         
                                                                                
      * TRAIGO LA HORA                                                          
           PERFORM 7000-I-TIME THRU 7000-F-TIME                                 
           PERFORM 8000-I-DATE THRU 8000-F-DATE                                 
                                                                                
      * MUEVO LOS CAMPOS PARA GRABAR REGISTRO *                                 
      *    MOVE LOW-VALUE      TO REG-CAJA-VIS                          00891501
      *    MOVE TIPDOCI        TO VI-TIP-DOC-VIS                        00891601
           MOVE TIPDOCI        TO AT-CS-TIP-DOC                                 
      *    MOVE NUMDOCI        TO VI-NRO-DOC-VIS                        00891701
           MOVE NUMDOCI        TO AT-CS-NRO-DOC                                 
      *    MOVE NROCAJI        TO VI-NRO-CAJA-VIS                       00891801
           MOVE NROCAJI        TO AT-CS-NRO-CAJA                                
           MOVE WS-YEAR        TO WV-YEAR                               00891901
           MOVE WS-MON         TO WV-MON                                00891901
           MOVE WS-DAY         TO WV-DAY                                00891901
      *    MOVE WV-DATE-V      TO VI-FECHA-VIS                          00891901
           MOVE WV-DATE-V      TO AT-CS-FECHA-INGRESO                           
           MOVE WS-HH          TO WV-HH-V                               00892001
           MOVE WS-MM          TO WV-MM-V                               00892001
           MOVE WS-SS          TO WV-SS-V                               00892001
      *    MOVE WV-TIME-V      TO VI-HORA-VIS                           00892001
           MOVE WV-TIME-V      TO AT-CS-HORA-INGRESO                            
      *    MOVE TITI           TO VI-TIT-AUT                            00892101
           MOVE TITI           TO AT-CS-TIP-TITULARIDAD                 00892901
                                                                                
      *    EXEC CICS WRITE                                              00893001
      *          FILE      (CT-DATASET3)                                00893101
      *          FROM      (REG-CAJA-VIS)                               00893201
      *          RIDFLD    (WS-COMAR-DATA3)                             00893301
      *          LENGTH    (CT-DATASET3-LEN)                            00893401
      *          KEYLENGTH (CT-DATASET3-KEY-LEN)                        00893501
      *          RESP      (WS-RESP)                                    00893601
      *          RESP2     (WS-RESP2)                                   00893701
      *    END-EXEC                                                     00893801
      *                                                                 00893901
      *    EVALUATE WS-RESP                                             00894001
      *    WHEN DFHRESP(NORMAL)                                         00894301
      *         MOVE 'REGISTRO ENTRADA EXITOSO' TO MSGO OF MCVIS54O     00894401
                                                                                
      *    WHEN DFHRESP(DUPREC)                                         00894101
      *         MOVE 'REGISTRO DUPLICADO' TO MSGO OF MCVIS54O           00894201
      *                                                                         
      *    WHEN OTHER                                                   00894501
      *         MOVE 'ERROR WRITE VISITA' TO MSGO OF MCVIS54O           00894801
      *         MOVE WS-RESP TO RESPO                                           
      *         MOVE WS-RESP2 TO RESP2O                                         
      *                                                                         
      *    END-EVALUATE.                                                00894901
                                                                                
           EXEC SQL                                                             
                                                                                
             INSERT INTO ALU0054.CSATENC(CS_TIP_DOC,                            
                                         CS_NRO_DOC,                            
                                         CS_NRO_CAJA,                           
                                         CS_FECHA_INGRESO,                      
                                         CS_HORA_INGRESO,                       
                                         CS_TIP_TITULARIDAD,                    
                                         CS_HORA_SALIDA)                        
              VALUES                                                            
                                                                                
                  (:AT-CS-TIP-DOC,                                              
                   :AT-CS-NRO-DOC,                                              
                   :AT-CS-NRO-CAJA,                                             
                   :AT-CS-FECHA-INGRESO,                                        
                   :AT-CS-HORA-INGRESO,                                         
                   :AT-CS-TIP-TITULARIDAD,                                      
                   :AT-CS-HORA-SALIDA)                                          
                                                                                
            END-EXEC.                                                           
                                                                                
            EVALUATE SQLCODE                                                    
              WHEN ZEROS                                                        
                  MOVE 'ALTA VISITA EXITOSA' TO MSGO OF MCVIS54O                
              WHEN 803                                                          
                  MOVE 'CLAVE DUPLICADA' TO MSGO OF MCVIS54O                    
              WHEN OTHER                                                        
                  MOVE 'ERROR ALTA VISITA' TO MSGO OF MCVIS54O                  
              END-EVALUATE.                                                     
                                                                                
       5000-F-WRITE. EXIT.                                                      
                                                                                
                                                                                
       6000-I-BUSCAR.                                                           
                                                                                
      * MUEVO LA KEY *                                                          
      *    MOVE LOW-VALUE      TO WS-COMAR-DATA3                                
           MOVE NROCAJI        TO AT-CS-NRO-CAJA                                
      *    MOVE WS-DAY         TO WV-DIA                                        
      *    MOVE WS-MON         TO WV-MES                                        
      *    MOVE WS-YEAR        TO WV-ANIO                                       
           MOVE WS-DATE        TO AT-CS-FECHA-INGRESO                           
           MOVE TIPDOCI        TO AT-CS-TIP-DOC                                 
           MOVE NUMDOCI        TO AT-CS-NRO-DOC                                 
      *    EXEC CICS STARTBR                                                    
      *              FILE          (CT-DATASET3)                                
      *              RIDFLD        (WS-COMAR-DATA3)                             
      *              KEYLENGTH     (CT-DATASET3-KEY-LEN)                        
      *              GTEQ                                                       
      *              RESP          (WS-RESP)                                    
      *              RESP2         (WS-RESP2)                                   
      *    END-EXEC                                                             
                                                                                
      *    EVALUATE WS-RESP                                                     
      *    WHEN DFHRESP(NORMAL)                                                 
      *         PERFORM UNTIL WS-FIN                                            
      *         EXEC CICS   READNEXT                                            
      *                     FILE          (CT-DATASET3)                         
      *                     INTO          (REG-CAJA-VIS)                        
      *                     LENGTH        (CT-DATASET3-LEN)                     
      *                     RIDFLD        (WS-COMAR-DATA3)                      
      *                     RESP          (WS-RESP)                             
      *                     RESP2         (WS-RESP2)                            
      *         END-EXEC                                                        
      *         EVALUATE WS-RESP                                                
      *         WHEN DFHRESP(NORMAL)                                            
      *              IF VI-NRO-CAJA-VIS = NROCAJI                               
      *                 IF VI-TIP-DOC-VIS = TIPDOCI                             
      *                    IF VI-NRO-DOC-VIS = NUMDOCI                          
      *                       SET WS-FIN TO TRUE                                
      *                    END-IF                                               
      *                 END-IF                                                  
      *              END-IF                                                     
      *                                                                         
      *              MOVE VI-TIP-DOC-VIS  TO TIPDOCO                            
      *              MOVE VI-NRO-DOC-VIS  TO NUMDOCO                            
      *              MOVE VI-NRO-CAJA-VIS TO NROCAJO                            
      *                                                                         
      *              MOVE VI-FECHA-VIS    TO WV-DATE-V                          
      *              MOVE WV-YEAR         TO ANIINGO                            
      *              MOVE WV-MON          TO MESINGO                            
      *              MOVE WV-DAY          TO DIAINGO                            
      *                                                                         
      *              MOVE VI-HORA-VIS     TO WV-TIME-V                          
      *              MOVE WV-HH-V         TO HORINGO                            
      *              MOVE WV-MM-V         TO MININGO                            
      *              MOVE WV-SS-V         TO SEGINGO                            
      *                                                                         
      *              MOVE VI-TIT-AUT      TO TITO                               
      *                                                                         
      *              MOVE 'PRESIONE PF10 PARA CONFIRMAR SALIDA'                 
      *                                   TO MSGO OF MCVIS54O                   
      *                                                                         
      *         WHEN OTHER                                                      
      *              MOVE 'ERROR READNEXT' TO MSGO OF MCVIS54O                  
      *              MOVE WS-RESP TO RESPO                                      
      *              MOVE WS-RESP2 TO RESP2O                                    
      *         END-EVALUATE                                                    
      *         END-PERFORM                                                     
      *                                                                         
      *         EXEC CICS                                                       
      *              ENDBR DATASET (CT-DATASET3)                                
      *         END-EXEC                                                        
      *                                                                         
      *    WHEN DFHRESP(NOTFND)                                                 
      *         MOVE 'VISITA NO ENCONTRADA' TO MSGO OF MCVIS54O                 
      *                                                                         
      *    WHEN OTHER                                                           
      *         MOVE 'ERROR STARTBR VISITA' TO MSGO OF MCVIS54O                 
      *         MOVE WS-RESP TO RESPO                                           
      *         MOVE WS-RESP2 TO RESP2O                                         
      *                                                                         
      *    END-EVALUATE.                                                        
                                                                                
           EXEC SQL                                                             
              SELECT  CS_TIP_DOC,                                               
                      CS_NRO_DOC,                                               
                      CS_NRO_CAJA,                                              
                      CS_FECHA_INGRESO,                                         
                      CS_HORA_INGRESO,                                          
                      CS_TIP_TITULARIDAD,                                       
                      CS_HORA_SALIDA                                            
              INTO                                                              
                      :AT-CS-TIP-DOC,                                           
                      :AT-CS-NRO-DOC,                                           
                      :AT-CS-NRO-CAJA,                                          
                      :AT-CS-FECHA-INGRESO,                                     
                      :AT-CS-HORA-INGRESO,                                      
                      :AT-CS-TIP-TITULARIDAD,                                   
                      :AT-CS-HORA-SALIDA                                        
                                                                                
              FROM ALU0054.CSATENC                                              
                                                                                
              WHERE CS_NRO_CAJA       = :AT-CS-NRO-CAJA AND                     
                    CS_FECHA_INGRESO  = :AT-CS-FECHA-INGRESO AND                
                    CS_HORA_INGRESO   = :AT-CS-HORA-INGRESO  AND                
                    CS_TIP_DOC        = :AT-CS-TIP-DOC       AND                
                    CS_NRO_DOC        = :AT-CS-NRO-DOC                          
           END-EXEC.                                                            
                                                                                
           EVALUATE SQLCODE                                                     
              WHEN ZEROS                                                        
                MOVE AT-CS-TIP-DOC      TO TIPDOCO                              
                MOVE AT-CS-NRO-DOC      TO NUMDOCO                              
                 MOVE AT-CS-NRO-CAJA     TO NROCAJO                             
                                                                                
                     MOVE AT-CS-FECHA-INGRESO TO WV-DATE-V                      
                     MOVE WV-YEAR            TO ANIINGO                         
                     MOVE WV-MON             TO MESINGO                         
                     MOVE WV-DAY             TO DIAINGO                         
                                                                                
                     MOVE AT-CS-HORA-INGRESO TO WV-TIME-V                       
                     MOVE WV-HH-V            TO HORINGO                         
                     MOVE WV-MM-V            TO MININGO                         
                     MOVE WV-SS-V            TO SEGINGO                         
                                                                                
                     MOVE AT-CS-TIP-TITULARIDAD TO TITO                         
                                                                                
             MOVE 'PRESIONE PF10 PARA CONFIRMAR' TO MSGO OF MCVIS54O            
                                                                                
              WHEN +100                                                         
                   MOVE 'VISITA NO ENCONTRADA' TO MSGO OF MCVIS54O              
              WHEN OTHER                                                        
                   MOVE 'ERROR VISITA' TO MSGO OF MCVIS54O                      
           END-EVALUATE.                                                        
                                                                                
       6000-F-BUSCAR. EXIT.                                                     
                                                                                
                                                                                
       6500-I-REWRITE.                                                          
                                                                                
           MOVE LOW-VALUE      TO WS-COMAR-DATA3                                
           MOVE NROCAJI        TO AT-CS-NRO-CAJA                                
           MOVE WS-DATE        TO AT-CS-FECHA-INGRESO                           
      *    MOVE WS-DAY         TO WV-DIA                                        
      *    MOVE WS-MON         TO WV-MES                                        
      *    MOVE WS-YEAR        TO WV-ANIO                                       
                                                                                
      *    EXEC CICS                                                            
      *         READ DATASET (CT-DATASET3)                                      
      *              RIDFLD (WS-COMAR-DATA3)                                    
      *              INTO   (REG-CAJA-VIS)                                      
      *              LENGTH (CT-DATASET3-LEN)                                   
      *              KEYLENGTH (CT-DATASET3-KEY-LEN)                            
      *              UPDATE                                                     
      *              EQUAL                                                      
      *              RESP (WS-RESP)                                             
      *              RESP2 (WS-RESP2)                                           
      *    END-EXEC.                                                            
      *                                                                         
      *    EVALUATE WS-RESP                                                     
      *    WHEN DFHRESP(NORMAL)                                                 
      *                                                                         
      *         PERFORM 7000-I-TIME   THRU 7000-F-TIME                          
      *         PERFORM 8500-I-DATE-S THRU 8500-F-DATE-S                        
      *         MOVE WS-HH          TO WV-HH-V                                  
      *         MOVE WS-MM          TO WV-MM-V                                  
      *         MOVE WS-SS          TO WV-SS-V                                  
      *         MOVE WV-TIME-V      TO VI-HORA-SALIDA                           
      *                                                                         
      *         EXEC CICS REWRITE                                               
      *              FILE (CT-DATASET3)                                         
      *              FROM (REG-CAJA-VIS)                                        
      *              LENGTH (CT-DATASET3-LEN)                                   
      *              RESP (WS-RESP)                                             
      *              RESP2 (WS-RESP2)                                           
      *         END-EXEC                                                        
      *         IF WS-RESP = DFHRESP (NORMAL)                                   
      *            MOVE LENGTH OF MCVIS54O TO WS-LONG                           
      *            MOVE LOW-VALUE TO WS-COMMAREA                                
      *            SET VAL-NOT-OK TO TRUE                                       
      *            SET WS-NO-FIN  TO TRUE                                       
      *            MOVE 'REGISTRO SALIDA EXITOSO' TO MSGO OF MCVIS54O           
      *                                                                         
      *         ELSE                                                            
      *            MOVE 'ERROR REGISTRO SALIDA' TO MSGO OF MCVIS54O             
      *            MOVE WS-RESP TO RESPO                                        
      *            MOVE WS-RESP2 TO RESP2O                                      
      *                                                                         
      *         END-IF                                                          
      *                                                                         
      *    WHEN DFHRESP(NOTFND)                                                 
      *         MOVE 'REGISTRO NO ENCONTRADO' TO MSGO OF MCVIS54O               
      *                                                                         
      *    WHEN OTHER                                                           
      *         MOVE 'ERROR READ FOR UPDATE VISITA' TO MSGO OF MCVIS54O         
      *         MOVE WS-RESP TO RESPO                                           
      *         MOVE WS-RESP2 TO RESP2O                                         
      *                                                                         
      *    END-EVALUATE.                                                        
                                                                                
           EXEC SQL                                                             
              SELECT  CS_TIP_DOC,                                               
                      CS_NRO_DOC,                                               
                      CS_NRO_CAJA,                                              
                      CS_FECHA_INGRESO,                                         
                      CS_HORA_INGRESO,                                          
                      CS_TIP_TITULARIDAD,                                       
                      CS_HORA_SALIDA                                            
              INTO                                                              
                      :AT-CS-TIP-DOC,                                           
                      :AT-CS-NRO-DOC,                                           
                      :AT-CS-NRO-CAJA,                                          
                      :AT-CS-FECHA-INGRESO,                                     
                      :AT-CS-HORA-INGRESO,                                      
                      :AT-CS-TIP-TITULARIDAD,                                   
                      :AT-CS-HORA-SALIDA                                        
                                                                                
              FROM ALU0054.CSATENC                                              
                                                                                
              WHERE CS_NRO_CAJA       = :AT-CS-NRO-CAJA AND                     
                    CS_FECHA_INGRESO  = :AT-CS-FECHA-INGRESO                    
           END-EXEC.                                                            
                                                                                
           EVALUATE SQLCODE                                                     
              WHEN ZEROS                                                        
                PERFORM 7000-I-TIME   THRU 7000-F-TIME                          
                PERFORM 8500-I-DATE-S THRU 8500-F-DATE-S                        
                MOVE WS-TIME         TO AT-CS-HORA-SALIDA                       
      *         MOVE WS-HH          TO WV-HH-V                                  
      *         MOVE WS-MM          TO WV-MM-V                                  
      *         MOVE WS-SS          TO WV-SS-V                                  
                                                                                
                EXEC SQL                                                        
                   UPDATE ALU0054.CSATENC                                       
                   SET CS_HORA_SALIDA = :AT-CS-HORA-SALIDA                      
                   WHERE CS_NRO_CAJA       = :AT-CS-NRO-CAJA AND                
                         CS_FECHA_INGRESO  = :AT-CS-FECHA-INGRESO               
                                                                                
                END-EXEC                                                        
                                                                                
                IF SQLCODE  = 0                                                 
                                                                                
                   MOVE LENGTH OF MCVIS54O TO WS-LONG                           
                   MOVE LOW-VALUE TO WS-COMMAREA                                
                   SET VAL-NOT-OK TO TRUE                                       
                   SET WS-NO-FIN  TO TRUE                                       
                   MOVE 'UPDATE SALIDA EXITOSO' TO MSGO OF MCVIS54O             
                  ELSE                                                          
                   MOVE 'ERROR UPDATE SALIDA' TO MSGO OF MCVIS54O               
                END-IF                                                          
                                                                                
              WHEN +100                                                         
                   MOVE 'VISITA NO ENCONTRADA' TO MSGO OF MCVIS54O              
              WHEN OTHER                                                        
                   MOVE 'ERROR VISITA' TO MSGO OF MCVIS54O                      
           END-EVALUATE.                                                        
       6500-F-REWRITE. EXIT.                                                    
                                                                                
                                                                                
       7000-I-TIME.                                                     01951022
                                                                        01960022
           EXEC CICS ASKTIME                                            01970022
             ABSTIME (WS-ABSTIME)                                       01980022
           END-EXEC.                                                    01990022
                                                                        02000022
           EXEC CICS FORMATTIME                                         02010022
             ABSTIME (WS-ABSTIME)                                       02020022
             DDMMYYYY (WS-FECHA) DATESEP(WS-SEP-DATE)                   02030022
             TIME (WS-HORA) TIMESEP(WS-SEP-HOUR)                        02040022
           END-EXEC.                                                    02050022
                                                                        02060022
           MOVE WS-FECHA TO FECHAO.                                     02070022
           MOVE WS-FECHA TO WS-DATE.                                            
           MOVE WS-HORA  TO WS-TIME.                                            
                                                                        02080022
       7000-F-TIME. EXIT.                                               02090022
                                                                        02100022
                                                                                
       8000-I-DATE.                                                     01951022
                                                                                
           MOVE WS-DAY TO DIAINGO.                                              
           MOVE WS-MON TO MESINGO.                                              
           MOVE WS-YEAR TO ANIINGO.                                             
                                                                                
           MOVE WS-HH TO HORINGO.                                               
           MOVE WS-MM TO MININGO.                                               
           MOVE WS-SS TO SEGINGO.                                               
                                                                                
                                                                                
       8000-F-DATE. EXIT.                                               01951022
                                                                                
       8500-I-DATE-S.                                                   01951022
                                                                                
           MOVE WS-DAY TO DIASALO.                                              
           MOVE WS-MON TO MESSALO.                                              
           MOVE WS-YEAR TO ANISALO.                                             
                                                                                
           MOVE WS-HH TO HORSALO.                                               
           MOVE WS-MM TO MINSALO.                                               
           MOVE WS-SS TO SEGSALO.                                               
                                                                                
                                                                                
       8500-F-DATE-S. EXIT.                                             01951022
                                                                                
       9000-I-PF12.                                                     02110022
                                                                        02120022
           EXEC CICS                                                    02130052
                SEND CONTROL ERASE                                      02140052
           END-EXEC                                                     02150052
                                                                        02160022
           EXEC CICS XCTL                                               02170077
                PROGRAM ('PGMMEN54')                                    02180077
           END-EXEC                                                     02190077
                                                                        02210022
           EXEC CICS                                                    02220052
                RETURN                                                  02230052
           END-EXEC.                                                    02240052
                                                                        02250022
       9000-F-PF12. EXIT.                                               02260022
                                                                        02261056
                                                                        02262056
       9999-I-FINAL.                                                    02262156
                                                                        02262256
           EXEC CICS                                                    02262356
             RETURN                                                     02262456
             TRANSID  ('S454')                                          02262577
             COMMAREA (WS-COMMAREA)                                     02262656
            END-EXEC.                                                   02262756
                                                                        02262856
       9999-F-FINAL. EXIT.                                              02262956
                                                                        02263056
                                                                        02270022

