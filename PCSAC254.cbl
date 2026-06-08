       IDENTIFICATION DIVISION.                                                 
       PROGRAM-ID. PCSAC254.                                                    
      ******************************************************************        
      * SISTEMA..: CAJAS DE SEGURIAD                                   *        
      * TRANSACC.: A254                                                *        
      * VERSION..: 01                                         FEB 2025 *        
      * ANALISTAS: MARIO DEANDREIS / JUAN ALMEIDA.                     *        
      *                                                                *        
      *                                                                *        
      * OBJETIVO.: MENU PF5 ABMC CAJAS DE SEGURIDAD.                   *        
      *            OPCION PF1 LISTADO DE CAJAS LIBRES/OCUPADAS.        *        
      *                                                                *        
      ******************************************************************        
       DATA DIVISION.                                                           
       FILE SECTION.                                                            
       WORKING-STORAGE SECTION.                                                 
                                                                                
       01 WS-DATASET.                                                           
          03 WS-DATASET-CAJA        PIC X(08)  VALUE 'MAECAJA'.                 
          03 WS-DATASET-CAJA-LEN    PIC S9(04) COMP  VALUE 080.                 
          03 WS-DATASET-CAJA-KEYLEN PIC S9(04) COMP  VALUE 003.                 
                                                                                
       01 WS-VARIABLES.                                                         
          05 WS-MAP-01              PIC X(07)        VALUE 'MCSA254'.           
          05 WS-MAPSET-01           PIC X(07)        VALUE 'MCSA254'.           
          03 WS-TERMINAL            PIC  X(04).                                 
          03 WS-SEND-MAP-LONG       PIC S9(04) COMP.                            
          03 WS-ABSTIME             PIC S9(16) COMP VALUE +0.                   
          03 WS-FECHA               PIC X(10)       VALUE SPACES.               
          03 WS-SEP-DATE            PIC X           VALUE '/'.                  
          03 WS-RESP                PIC S9(04) COMP.                            
          03 WS-RESP2               PIC S9(04) COMP.                            
          03 WS-FIN-LAZO-CAJAS      PIC X.                                      
          03 WS-I                   PIC 99.                                     
          03 WS-J                   PIC 99.                                     
          03 WS-LOW-VALUE           PIC X(60).                                  
          03 WS-HORA                PIC X(08)       VALUE SPACES.               
          03 WS-SEP-HOUR            PIC X           VALUE ':'.                  
          03 WS-MAP-MSG             PIC X(72).                                  
          03 WS-KEY-CAJA            PIC 9(03) VALUE ZEROS.                      
          03 WS-KEY-CAJA-AUX        PIC 9(03).                                  
          03 WS-TABLA-AUX.                                                      
             05 WS-NUMEROS-AUX      OCCURS 20 TIMES.                            
                10 WS-NROCAJA-AUX   PIC 9(03).                                  
                                                                                
       01 WS-FECHA-ALT.                                                         
          03 WS-DIA                 PIC X(2)   VALUE ZEROS.                     
          03 FILLER                 PIC X(1)   VALUE '/'.                       
          03 WS-MES                 PIC X(2)   VALUE ZEROS.                     
          03 FILLER                 PIC X(1)   VALUE '/'.                       
          03 WS-ANIO                PIC X(4)   VALUE ZEROS.                     
                                                                                
       01 WS-COMMAREA.                                                          
          03 WS-COMAR-MARCA-ACTIVA  PIC X(01).                                  
          03 WS-COMAR-TIP-CAJA      PIC X(03).                                  
          03 WS-COMAR-ESTINI        PIC 9(01).                                  
          03 WS-COMAR-CAJAS         PIC 9(02).                                  
          03 WS-COMAR-I             PIC 9(02).                                  
          03 WS-COMAR-TABLA.                                                    
             05 WS-CM-NUMEROS  OCCURS 20 TIMES.                                 
                10 WS-CM-NROCAJA        PIC 9(03).                              
          03 WS-COMAR-PRI-CAJA      PIC 9(03).                                  
          03 WS-COMAR-ULT-CAJA      PIC 9(03).                                  
          03 WS-CM-CONFIRMAR        PIC X(01).                                  
          03 WS-COMAR-TIP-CAJA2     PIC X(03).                                  
          03 FILLER                 PIC X(44).                                  
                                                                                
       01 FILLER       PIC X(30) VALUE '*-> COPY DEL MAPA'.                     
       COPY MCSA254.                                                            
                                                                                
       01 FILLER       PIC X(30) VALUE '*-> COPY DFHBMSCA'.                     
       COPY DFHBMSCA.                                                           
                                                                                
       01 FILLER       PIC X(30) VALUE '*-> COPY DE DFHAID'.                    
       COPY DFHAID.                                                             
                                                                                
       01 FILLER       PIC X(30) VALUE '*-> COPY ESTRUCTURA CAJAS   '.          
       COPY CSCAJA.                                                             
                                                                                
       LINKAGE SECTION.                                                         
                                                                                
         01 DFHCOMMAREA PIC X(500).                                             
                                                                                
      *----------------------------------------------------------------         
      *                                                                         
      *----------------------------------------------------------------         
       PROCEDURE DIVISION USING DFHCOMMAREA.                                    
                                                                                
       MAIN-PROGRAM.                                                            
                                                                                
           MOVE DFHCOMMAREA TO WS-COMMAREA.                                     
           MOVE LOW-VALUE   TO WS-LOW-VALUE.                                    
           MOVE LENGTH OF MCSA254O TO WS-SEND-MAP-LONG.                         
                                                                                
           IF WS-COMAR-ESTINI = 0                                               
              PERFORM 1000I-INICIALIZAR-MAP                                     
                 THRU 1000F-INICIALIZAR-MAP                                     
           END-IF.                                                              
                                                                                
           PERFORM 1100I-RECEIVE-MAP                                            
              THRU 1100F-RECEIVE-MAP.                                           
                                                                                
           PERFORM 1200I-EVAL-TECLA-PULSADA                                     
              THRU 1200F-EVAL-TECLA-PULSADA.                                    
                                                                                
       MAIN-PROGRAM-FINAL. EXIT.                                                
                                                                                
      *----------------------------------------------------------------         
      * INICIALIZAR EL MAPA DE LA PANTALLA.                                     
      *----------------------------------------------------------------         
       1000I-INICIALIZAR-MAP.                                                   
                                                                                
           MOVE LOW-VALUES TO MCSA254O                                          
           MOVE 1          TO WS-COMAR-ESTINI                                   
           MOVE 1          TO WS-COMAR-I                                        
           MOVE 0          TO WS-COMAR-CAJAS                                    
           MOVE "SMA"      TO WS-COMAR-TIP-CAJA                                 
           MOVE SPACES     TO WS-COMAR-TABLA                                    
           MOVE ZEROS      TO WS-COMAR-PRI-CAJA                                 
           MOVE ZEROS      TO WS-COMAR-ULT-CAJA                                 
           MOVE WS-COMAR-PRI-CAJA TO WS-KEY-CAJA-AUX                            
                                                                                
           PERFORM 1500I-AVANZAR-PAG                                            
              THRU 1500F-AVANZAR-PAG                                            
                                                                                
           PERFORM 1400I-DATE-TIME                                              
              THRU 1400F-DATE-TIME                                              
                                                                                
           PERFORM 1300I-SEND-MAP                                               
              THRU 1300F-SEND-MAP                                               
                                                                                
           IF WS-RESP = DFHRESP(NORMAL)                                         
              PERFORM 9000I-RETURN-TRANSID                                      
                 THRU 9000F-RETURN-TRANSID                                      
           ELSE                                                                 
              MOVE 'TRANS. FINALIZADA C/ERROR' TO WS-MAP-MSG                    
              PERFORM 9900I-VISUALIZAR-ERROR                                    
                 THRU 9900F-VISUALIZAR-ERROR                                    
           END-IF.                                                              
                                                                                
       1000F-INICIALIZAR-MAP. EXIT.                                             
                                                                                
      *----------------------------------------------------------------         
      * RECIBIR EL MAPA DESDE LA PANTALLA.                                      
      *----------------------------------------------------------------         
       1100I-RECEIVE-MAP.                                                       
                                                                                
           EXEC CICS RECEIVE                                                    
              MAP    (WS-MAP-01)                                                
              MAPSET (WS-MAPSET-01)                                             
              INTO   (MCSA254I)                                                 
              RESP   (WS-RESP)                                                  
              RESP2  (WS-RESP2)                                                 
           END-EXEC.                                                            
                                                                                
       1100F-RECEIVE-MAP. EXIT.                                                 
                                                                                
      *----------------------------------------------------------------         
      * EVALUAR LA TECLA PULSADA POR EL OPERADOR.                               
      *----------------------------------------------------------------         
       1200I-EVAL-TECLA-PULSADA.                                                
                                                                                
      *    PERFORM 1580I-COMAR-PANT                                             
      *       THRU 1580F-COMAR-PANT                                             
                                                                                
           EVALUATE EIBAID                                                      
                                                                                
              WHEN DFHPF7                                                       
                                                                                
                 MOVE WS-COMAR-PRI-CAJA TO WS-KEY-CAJA-AUX                      
                 PERFORM 1540I-RETRO-PAG                                        
                    THRU 1540F-RETRO-PAG                                        
                                                                                
              WHEN DFHPF8                                                       
                                                                                
                 MOVE WS-COMAR-ULT-CAJA TO WS-KEY-CAJA-AUX                      
                 PERFORM 1500I-AVANZAR-PAG                                      
                    THRU 1500F-AVANZAR-PAG                                      
                                                                                
              WHEN DFHPF12                                                      
                 PERFORM 9999I-VOLVER                                           
                    THRU 9999F-VOLVER                                           
              WHEN OTHER                                                        
                 MOVE 'TECLA PRESIONADA INVALIDA' TO                            
                      MSGO                                                      
                                                                                
                 PERFORM 9500I-VISUALIZAR-MENSAJE                               
                    THRU 9500F-VISUALIZAR-MENSAJE                               
                                                                                
           END-EVALUATE.                                                        
                                                                                
       1200F-EVAL-TECLA-PULSADA. EXIT.                                          
                                                                                
      *----------------------------------------------------------------         
      * ENVIAR EL MAPA A LA PANTALLA.                                           
      *----------------------------------------------------------------         
       1300I-SEND-MAP.                                                          
                                                                                
           MOVE LENGTH OF MCSA254O TO WS-SEND-MAP-LONG                          
                                                                                
           EXEC CICS                                                            
              SEND MAP (WS-MAP-01)                                              
              MAPSET (WS-MAPSET-01)                                             
              FROM   (MCSA254O)                                                 
              LENGTH (WS-SEND-MAP-LONG)                                         
              ERASE                                                             
              FREEKB                                                            
              RESP (WS-RESP)                                                    
              CURSOR                                                            
           END-EXEC.                                                            
                                                                                
       1300F-SEND-MAP. EXIT.                                                    
                                                                                
      *----------------------------------------------------------------         
      * RECUPERAR FECHA Y HORA DEL SISTEMA.                                     
      *----------------------------------------------------------------         
       1400I-DATE-TIME.                                                         
                                                                                
           EXEC CICS ASKTIME                                                    
              ABSTIME (WS-ABSTIME)                                              
           END-EXEC.                                                            
                                                                                
           EXEC CICS FORMATTIME                                                 
              ABSTIME (WS-ABSTIME)                                              
              DDMMYYYY (WS-FECHA) DATESEP(WS-SEP-DATE)                          
              TIME (WS-HORA) TIMESEP(WS-SEP-HOUR)                               
           END-EXEC.                                                            
                                                                                
           MOVE WS-FECHA TO FECHAO.                                             
           MOVE WS-HORA  TO HORAO.                                              
                                                                                
       1400F-DATE-TIME. EXIT.                                                   
                                                                                
      *----------------------------------------------------------------         
      * LEER MAESTRO DE CAJAS AVANZANDO DE A UNA PAGINA POR VEZ.                
      *----------------------------------------------------------------         
       1500I-AVANZAR-PAG.                                                       
                                                                                
           MOVE 'N' TO WS-FIN-LAZO-CAJAS                                        
                                                                                
           MOVE WS-KEY-CAJA-AUX TO WS-KEY-CAJA.                                 
           MOVE ZEROS TO WS-COMAR-I.                                            
                                                                                
           PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > 20                     
              MOVE WS-LOW-VALUE(1: 3) TO WS-NROCAJA-AUX(WS-I)                   
           END-PERFORM.                                                         
                                                                                
           PERFORM 8000I-STARTBR-CAJA                                           
              THRU 8000F-STARTBR-CAJA                                           
                                                                                
           IF WS-RESP = DFHRESP(NORMAL)                                         
                                                                                
              PERFORM 8120I-READNEXT-CAJA                                       
                 THRU 8120F-READNEXT-CAJA                                       
                                                                                
              PERFORM UNTIL WS-FIN-LAZO-CAJAS = 'S'                             
                                                                                
                 EVALUATE WS-RESP                                               
                    WHEN DFHRESP(NORMAL)                                        
                                                                                
                       IF CS-TIP-CAJA = WS-COMAR-TIP-CAJA AND                   
                          CS-MARCA-ACTIVA = WS-COMAR-MARCA-ACTIVA               
                          ADD 1 TO WS-COMAR-I                                   
                          IF WS-COMAR-I <= 20                                   
                             IF WS-COMAR-I = 1                                  
                                MOVE CS-CLAVE TO                                
                                     WS-COMAR-PRI-CAJA                          
                             ELSE                                               
                                MOVE CS-CLAVE TO                                
                                     WS-COMAR-ULT-CAJA                          
                             END-IF                                             
                             MOVE CS-CLAVE TO                                   
                                  WS-NROCAJA-AUX(WS-COMAR-I)                    
                          ELSE                                                  
                                                                                
                             PERFORM 8200I-ENDBR-MAE-CAJA                       
                                THRU 8200F-ENDBR-MAE-CAJA                       
                                                                                
                             MOVE 20 TO WS-COMAR-I                              
                                                                                
                             PERFORM 1520I-AUX-A-COM                            
                                THRU 1520F-AUX-A-COM                            
                                                                                
                             MOVE WS-CM-NROCAJA(20) TO                          
                                  WS-COMAR-ULT-CAJA                             
                                                                                
                             PERFORM 1580I-COMAR-PANT                           
                                THRU 1580F-COMAR-PANT                           
                                                                                
                            PERFORM 9500I-VISUALIZAR-MENSAJE                    
                               THRU 9500F-VISUALIZAR-MENSAJE                    
                                                                                
                          END-IF                                                
                       END-IF                                                   
                                                                                
                       PERFORM 8120I-READNEXT-CAJA                              
                          THRU 8120F-READNEXT-CAJA                              
                                                                                
                    WHEN DFHRESP(ENDFILE)                                       
                                                                                
                       PERFORM 8200I-ENDBR-MAE-CAJA                             
                          THRU 8200F-ENDBR-MAE-CAJA                             
                                                                                
                       IF WS-COMAR-I > 1                                        
                                                                                
                          PERFORM 1520I-AUX-A-COM                               
                             THRU 1520F-AUX-A-COM                               
                                                                                
                          MOVE WS-CM-NROCAJA(WS-COMAR-I) TO                     
                               WS-COMAR-ULT-CAJA                                
                                                                                
                          PERFORM 1580I-COMAR-PANT                              
                             THRU 1580F-COMAR-PANT                              
                                                                                
                       ELSE                                                     
                          MOVE 'SE ALCANZO EL FIN DE LA LISTA' TO MSGO          
                       END-IF                                                   
                                                                                
                       PERFORM 9500I-VISUALIZAR-MENSAJE                         
                          THRU 9500F-VISUALIZAR-MENSAJE                         
                                                                                
                    WHEN OTHER                                                  
                       MOVE 'ERROR ARCHIVO CAJAS: READNEXT' TO MSGO             
                                                                                
                       PERFORM 8200I-ENDBR-MAE-CAJA                             
                          THRU 8200F-ENDBR-MAE-CAJA                             
                                                                                
                       PERFORM 9500I-VISUALIZAR-MENSAJE                         
                          THRU 9500F-VISUALIZAR-MENSAJE                         
                                                                                
                    END-EVALUATE                                                
                                                                                
              END-PERFORM                                                       
                                                                                
           ELSE                                                                 
              MOVE 'ERROR ARCHIVO CAJAS: STARTBR ASC' TO MSGO                   
                                                                                
              PERFORM 9500I-VISUALIZAR-MENSAJE                                  
                 THRU 9500F-VISUALIZAR-MENSAJE                                  
                                                                                
           END-IF.                                                              
                                                                                
       1500F-AVANZAR-PAG. EXIT.                                                 
                                                                                
      *----------------------------------------------------------------         
      * TRASLADAR VALORES DE LA TABLA DE CAJA AUX A LA DE LA COMMAR ASC         
      *----------------------------------------------------------------         
       1520I-AUX-A-COM.                                                         
                                                                                
           PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > 20                     
              MOVE WS-LOW-VALUE(1: 3) TO WS-CM-NROCAJA(WS-I)                    
           END-PERFORM.                                                         
                                                                                
           MOVE ZEROS TO WS-J.                                                  
                                                                                
           PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-COMAR-I             
              ADD 1 TO WS-J                                                     
              MOVE WS-NROCAJA-AUX(WS-I) TO                                      
                   WS-CM-NROCAJA(WS-J)                                          
           END-PERFORM.                                                         
                                                                                
       1520F-AUX-A-COM. EXIT.                                                   
                                                                                
      *----------------------------------------------------------------         
      * LEER MAESTRO DE CAJAS RETROCEDIENDO DE A UNA PAGINA POR VEZ.            
      *----------------------------------------------------------------         
       1540I-RETRO-PAG.                                                         
                                                                                
           MOVE 'N' TO WS-FIN-LAZO-CAJAS                                        
                                                                                
           MOVE WS-KEY-CAJA-AUX TO WS-KEY-CAJA.                                 
           MOVE ZEROS TO WS-COMAR-I.                                            
                                                                                
           PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > 20                     
              MOVE WS-LOW-VALUE(1: 3) TO WS-NROCAJA-AUX(WS-I)                   
           END-PERFORM.                                                         
                                                                                
           PERFORM 8000I-STARTBR-CAJA                                           
              THRU 8000F-STARTBR-CAJA.                                          
                                                                                
           IF WS-RESP = DFHRESP(NORMAL)                                         
                                                                                
              PERFORM 8140I-READPREV-CAJA                                       
                 THRU 8140F-READPREV-CAJA                                       
                                                                                
              PERFORM UNTIL WS-FIN-LAZO-CAJAS = 'S'                             
                                                                                
                 EVALUATE WS-RESP                                               
                    WHEN DFHRESP(NORMAL)                                        
                                                                                
                       IF CS-TIP-CAJA = WS-COMAR-TIP-CAJA AND                   
                          CS-MARCA-ACTIVA = WS-COMAR-MARCA-ACTIVA               
                          ADD 1 TO WS-COMAR-I                                   
                          IF WS-COMAR-I <= 20                                   
                             IF WS-COMAR-I = 1                                  
                                MOVE CS-CLAVE TO                                
                                     WS-COMAR-ULT-CAJA                          
                             ELSE                                               
                                MOVE CS-CLAVE TO                                
                                     WS-COMAR-PRI-CAJA                          
                             END-IF                                             
                             MOVE CS-CLAVE TO                                   
                                  WS-NROCAJA-AUX(WS-COMAR-I)                    
                          ELSE                                                  
                                                                                
                             PERFORM 8200I-ENDBR-MAE-CAJA                       
                                THRU 8200F-ENDBR-MAE-CAJA                       
                                                                                
                             MOVE 20 TO WS-COMAR-I                              
                                                                                
                             PERFORM 1560I-AUX-A-COM-IN                         
                                THRU 1560F-AUX-A-COM-IN                         
                                                                                
                             MOVE WS-CM-NROCAJA(20) TO                          
                                 WS-COMAR-ULT-CAJA                              
                                                                                
                             PERFORM 1580I-COMAR-PANT                           
                                THRU 1580F-COMAR-PANT                           
                                                                                
                            PERFORM 9500I-VISUALIZAR-MENSAJE                    
                               THRU 9500F-VISUALIZAR-MENSAJE                    
                                                                                
                          END-IF                                                
                       END-IF                                                   
                                                                                
                       PERFORM 8140I-READPREV-CAJA                              
                          THRU 8140F-READPREV-CAJA                              
                                                                                
                    WHEN DFHRESP(ENDFILE)                                       
      *             WHEN DFHRESP(NOTFND)                                        
                                                                                
                       PERFORM 8200I-ENDBR-MAE-CAJA                             
                          THRU 8200F-ENDBR-MAE-CAJA                             
                                                                                
                       MOVE 'SE ALCANZO EL INICIO DE LA LISTA' TO               
                            MSGO                                                
                                                                                
                       MOVE ZEROS TO                                            
                            WS-COMAR-PRI-CAJA                                   
                                                                                
                       MOVE WS-COMAR-PRI-CAJA TO WS-KEY-CAJA-AUX                
                                                                                
                       PERFORM 1500I-AVANZAR-PAG                                
                          THRU 1500F-AVANZAR-PAG                                
                                                                                
                       PERFORM 9500I-VISUALIZAR-MENSAJE                         
                          THRU 9500F-VISUALIZAR-MENSAJE                         
                                                                                
                    WHEN OTHER                                                  
                       MOVE 'ERROR ARCHIVO CAJAS: READPREV' TO MSGO             
                                                                                
                       PERFORM 8200I-ENDBR-MAE-CAJA                             
                          THRU 8200F-ENDBR-MAE-CAJA                             
                                                                                
                       PERFORM 9500I-VISUALIZAR-MENSAJE                         
                          THRU 9500F-VISUALIZAR-MENSAJE                         
                                                                                
                    END-EVALUATE                                                
                                                                                
              END-PERFORM                                                       
                                                                                
           ELSE                                                                 
              MOVE 'ERROR ARCHIVO CAJAS: STARTBR DES' TO MSGO                   
                                                                                
              PERFORM 9500I-VISUALIZAR-MENSAJE                                  
                 THRU 9500F-VISUALIZAR-MENSAJE                                  
                                                                                
           END-IF.                                                              
                                                                                
       1540F-RETRO-PAG. EXIT.                                                   
                                                                                
      *----------------------------------------------------------------         
      * TRASLADAR VALORES DE LA TABLA DE CAJA AUX A LA DE LA COMMAR INV         
      *----------------------------------------------------------------         
       1560I-AUX-A-COM-IN.                                                      
                                                                                
           PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > 20                     
              MOVE WS-LOW-VALUE(1: 3) TO WS-CM-NROCAJA(WS-I)                    
           END-PERFORM.                                                         
                                                                                
           MOVE ZEROS TO WS-J.                                                  
                                                                                
           PERFORM VARYING WS-I FROM WS-COMAR-I BY -1 UNTIL WS-I < 1            
              ADD 1 TO WS-J                                                     
              MOVE WS-NROCAJA-AUX(WS-I) TO                                      
                   WS-CM-NROCAJA(WS-J)                                          
           END-PERFORM.                                                         
                                                                                
       1560F-AUX-A-COM-IN. EXIT.                                                
                                                                                
      *----------------------------------------------------------------         
      * MOVE CAMPOS DE LA TABLA DE LA COMMAR A LOS CAMPOS DEL MAPA.             
      *----------------------------------------------------------------         
       1580I-COMAR-PANT.                                                        
                                                                                
           MOVE WS-COMAR-TIP-CAJA TO TIPOO                                      
           MOVE WS-COMAR-MARCA-ACTIVA TO MACTO                                  
                                                                                
           MOVE WS-CM-NROCAJA(1)  TO CJ1O                                       
           MOVE WS-CM-NROCAJA(2)  TO CJ2O                                       
           MOVE WS-CM-NROCAJA(3)  TO CJ3O                                       
           MOVE WS-CM-NROCAJA(4)  TO CJ4O                                       
           MOVE WS-CM-NROCAJA(5)  TO CJ5O                                       
           MOVE WS-CM-NROCAJA(6)  TO CJ6O                                       
           MOVE WS-CM-NROCAJA(7)  TO CJ7O                                       
           MOVE WS-CM-NROCAJA(8)  TO CJ8O                                       
           MOVE WS-CM-NROCAJA(9)  TO CJ9O                                       
           MOVE WS-CM-NROCAJA(10) TO CJ10O                                      
           MOVE WS-CM-NROCAJA(11) TO CJ11O                                      
           MOVE WS-CM-NROCAJA(12) TO CJ12O                                      
           MOVE WS-CM-NROCAJA(13) TO CJ13O                                      
           MOVE WS-CM-NROCAJA(14) TO CJ14O                                      
           MOVE WS-CM-NROCAJA(15) TO CJ15O                                      
           MOVE WS-CM-NROCAJA(16) TO CJ16O                                      
           MOVE WS-CM-NROCAJA(17) TO CJ17O                                      
           MOVE WS-CM-NROCAJA(18) TO CJ18O                                      
           MOVE WS-CM-NROCAJA(19) TO CJ19O                                      
           MOVE WS-CM-NROCAJA(20) TO CJ20O.                                     
                                                                                
                                                                                
       1580F-COMAR-PANT. EXIT.                                                  
                                                                                
      *----------------------------------------------------------------         
      * START BROWSE EN EL ARCHIVO MAESTRO DE CAJAS DE SEGURIDAD ASC.           
      *----------------------------------------------------------------         
       8000I-STARTBR-CAJA.                                                      
                                                                                
           MOVE LENGTH OF CS-CLAVE TO WS-DATASET-CAJA-KEYLEN                    
                                                                                
           EXEC CICS                                                            
               STARTBR FILE (WS-DATASET-CAJA)                                   
               RIDFLD    (WS-KEY-CAJA)                                          
               KEYLENGTH (WS-DATASET-CAJA-KEYLEN)                               
               GTEQ                                                             
               RESP   (WS-RESP)                                                 
               RESP2  (WS-RESP2)                                                
           END-EXEC.                                                            
                                                                                
       8000F-STARTBR-CAJA. EXIT.                                                
                                                                                
      *----------------------------------------------------------------         
      * LEER PROXIMO REGISTRO DEL MAESTRO DE CAJAS DE SEGURIDAD.                
      *----------------------------------------------------------------         
       8120I-READNEXT-CAJA.                                                     
                                                                                
           MOVE LENGTH OF CS-CAJA TO WS-DATASET-CAJA-LEN                        
                                                                                
           EXEC CICS                                                            
              READNEXT FILE   (WS-DATASET-CAJA)                                 
              INTO   (CS-CAJA)                                                  
              LENGTH (WS-DATASET-CAJA-LEN)                                      
              RIDFLD (WS-KEY-CAJA)                                              
              RESP   (WS-RESP)                                                  
              RESP2  (WS-RESP2)                                                 
           END-EXEC.                                                            
                                                                                
       8120F-READNEXT-CAJA. EXIT.                                               
                                                                                
      *----------------------------------------------------------------         
      * LEER REGISTRO PREVIO DEL MAESTRO DE CAJAS DE SEGURIDAD.                 
      *----------------------------------------------------------------         
       8140I-READPREV-CAJA.                                                     
                                                                                
           MOVE LENGTH OF CS-CAJA TO WS-DATASET-CAJA-LEN                        
                                                                                
           EXEC CICS                                                            
              READPREV FILE (WS-DATASET-CAJA)                                   
              INTO   (CS-CAJA)                                                  
              LENGTH (WS-DATASET-CAJA-LEN)                                      
              RIDFLD (WS-KEY-CAJA)                                              
              RESP   (WS-RESP)                                                  
              RESP2  (WS-RESP2)                                                 
           END-EXEC.                                                            
                                                                                
       8140F-READPREV-CAJA. EXIT.                                               
                                                                                
      *----------------------------------------------------------------         
      * END BROWSE EN EL ARCHIVO MAESTRO DE CAJAS DE SEGURIDAD.                 
      *----------------------------------------------------------------         
                                                                                
       8200I-ENDBR-MAE-CAJA.                                                    
                                                                                
           EXEC CICS                                                            
              ENDBR DATASET (WS-DATASET-CAJA)                                   
           END-EXEC.                                                            
                                                                                
       8200F-ENDBR-MAE-CAJA. EXIT.                                              
                                                                                
      *----------------------------------------------------------------         
      * PROCESO PARA UTILIZAR EL MODO PRE-CONVERSACIONAL.                       
      *----------------------------------------------------------------         
       9000I-RETURN-TRANSID.                                                    
                                                                                
           EXEC CICS                                                            
              RETURN                                                            
              TRANSID  ('A254')                                                 
              COMMAREA (WS-COMMAREA)                                            
           END-EXEC.                                                            
                                                                                
       9000F-RETURN-TRANSID. EXIT.                                              
                                                                                
                                                                                
      *----------------------------------------------------------------         
      * VISUALIZAR MENSAJE EN PANTALLA.                                         
      *----------------------------------------------------------------         
       9500I-VISUALIZAR-MENSAJE.                                                
                                                                                
           PERFORM 1400I-DATE-TIME                                              
              THRU 1400F-DATE-TIME                                              
                                                                                
           MOVE LENGTH OF MCSA254O  TO WS-SEND-MAP-LONG                         
                                                                                
           PERFORM 1300I-SEND-MAP                                               
              THRU 1300F-SEND-MAP                                               
                                                                                
           PERFORM 9000I-RETURN-TRANSID                                         
              THRU 9000F-RETURN-TRANSID.                                        
                                                                                
       9500F-VISUALIZAR-MENSAJE. EXIT.                                          
                                                                                
      *----------------------------------------------------------------         
      * VISUALIZAR MENSAJE DE ERROR.                                            
      *----------------------------------------------------------------         
       9900I-VISUALIZAR-ERROR.                                                  
                                                                                
           EXEC CICS                                                            
              SEND CONTROL ERASE                                                
           END-EXEC.                                                            
                                                                                
           MOVE WS-MAP-MSG TO MSGO                                              
                                                                                
           EXEC CICS                                                            
              SEND TEXT                                                         
              FROM (WS-MAP-MSG)                                                 
           END-EXEC.                                                            
                                                                                
       9900F-VISUALIZAR-ERROR. EXIT.                                            
                                                                                
      *----------------------------------------------------------------         
      * PROCESO PARA VOLVER CON PF12.                                           
      *----------------------------------------------------------------         
       9999I-VOLVER.                                                            
                                                                                
           EXEC CICS                                                            
              SEND CONTROL ERASE                                                
           END-EXEC                                                             
                                                                                
           EXEC CICS XCTL                                                       
                PROGRAM ('PCSACT54')                                            
           END-EXEC.                                                            
                                                                                
       9999F-VOLVER. EXIT.                                                      
                                                                                

