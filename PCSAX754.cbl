       IDENTIFICATION DIVISION.                                         00010022
       PROGRAM-ID PCSAX754.                                             00020071
      ******************************************************************        
      * SISTEMA..: CAJAS DE SEGURIAD                                   *        
      * TRANSACC.: S754                                                *        
      * VERSION..: 01                                         FEB 2025 *        
      * ANALISTAS: MARIO DEANDREIS / JUAN ALMEIDA.                     *        
      *                                                                *        
      * OBJETIVO.: MENU MENU ABMC RELACION CLIENTE/CAJA.               *        
      *            OPCION PF7 MODIFICACION CUENTA RELACION CLIENTE/CAJ.*        
      *                                                                *        
      ******************************************************************        
       DATA DIVISION.                                                   00030022
       FILE SECTION.                                                    00040022
       WORKING-STORAGE SECTION.                                         00050022
                                                                        00050171
       01 WS-DATASET.                                                   00070022
          03 WS-DATASET-RELA         PIC X(08)  VALUE 'RELACCS'.        00250097
          03 WS-DATASET-RELA-LEN     PIC S9(04) COMP VALUE 080.         00260032
          03 WS-DATASET-RELA-KEY-LEN PIC S9(04) COMP VALUE 016.         00261064
                                                                        00270022
       01 WS-VARIABLES.                                                 00280022
          03 WS-MAP-01               PIC X(07)       VALUE 'MCSB954'.   00323097
          03 WS-MAPSET-01            PIC X(07)       VALUE 'MCSA954'.   00324097
          03 WS-SEND-MAP-LONG        PIC S9(04) COMP.                           
          03 WS-COMAR-LONG           PIC S9(04) COMP.                           
          03 WS-ABSTIME              PIC S9(16) COMP VALUE +0.          00340022
          03 WS-FECHA                PIC X(10)       VALUE SPACES.      00350022
          03 WS-SEP-DATE             PIC X           VALUE '/'.         00360022
          03 WS-HORA                 PIC X(08)       VALUE SPACES.      00370022
          03 WS-SEP-HOUR             PIC X           VALUE ':'.         00380022
          03 WS-RESP                 PIC S9(04) COMP.                   00390022
          03 WS-RESP2                PIC S9(04) COMP.                   00390022
          03 WS-NORMAL               PIC X VALUE '*'.                   00410022
          03 WS-ENTER                PIC X VALUE ' '.                   00420022
          03 WS-LOW-VALUE            PIC X(60).                                 
          03 WS-MAP-MSG              PIC X(72).                                 
          03 WS-TIP-DOC              PIC X(02).                                 
                                                                        00430022
       01 WS-FECHA-AAAAMMDD.                                                    
          03 WS-AAAAMMDD-ANIO          PIC 9(04) VALUE ZEROS.                   
          03 WS-AAAAMMDD-MES           PIC 9(02) VALUE ZEROS.                   
          03 WS-AAAAMMDD-DIA           PIC 9(02) VALUE ZEROS.                   
                                                                                
       01 WS-COMMAREA.                                                          
          03 WS-COMMAREA-CLAVE.                                                 
             05 WS-COMAR-TIPDOC        PIC X(02).                               
             05 WS-COMAR-NRODOC        PIC 9(11).                               
             05 WS-COMAR-CAJA          PIC 9(03).                               
          03 WS-COMAR-DATOS.                                                    
             05 WS-COMAR-NUMCTA        PIC 9(05).                               
             05 WS-COMAR-TDOCAU        PIC X(02).                               
             05 WS-COMAR-NDOCAU        PIC 9(11).                               
             05 WS-COMAR-PORCOM        PIC 9(03).                               
             05 WS-COMAR-DAY           PIC 9(02).                               
             05 WS-COMAR-MONTH         PIC 9(02).                               
             05 WS-COMAR-YEAR          PIC 9(04).                               
             05 WS-COMAR-NUMCTA-NUE    PIC 9(05).                               
          03 WS-PASO-PANTALLA          PIC 9(01).                               
                                                                                
       COPY MCSA954.                                                    00552097
       COPY DFHBMSCA.                                                   00560027
       COPY DFHAID.                                                     00570022
       COPY CSRELAC.                                                    00580097
                                                                        00591022
       LINKAGE SECTION.                                                 00600022
                                                                        00610022
         01 DFHCOMMAREA PIC X(70).                                      00620096
                                                                        00630022
      *----------------------------------------------------------------         
      *                                                                         
      *----------------------------------------------------------------         
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00640054
       MAIN-PROGRAM.                                                    00650022
                                                                        00660022
           MOVE DFHCOMMAREA TO WS-COMMAREA.                             00750022
           MOVE LOW-VALUE   TO WS-LOW-VALUE.                                    
           MOVE LENGTH OF MCSB954O TO WS-SEND-MAP-LONG.                         
                                                                                
           IF EIBCALEN = 0                                                      
              PERFORM 1000I-INICIALIZAR-MAP                                     
                 THRU 1000F-INICIALIZAR-MAP                                     
           END-IF.                                                              
                                                                                
           PERFORM 1100I-RECEIVE-MAP                                            
              THRU 1100F-RECEIVE-MAP.                                           
                                                                                
           EVALUATE WS-PASO-PANTALLA                                            
              WHEN  2                                                           
                 PERFORM 1210I-COMAR-A-PAN-CLA                                  
                    THRU 1210F-COMAR-A-PAN-CLA                                  
                 PERFORM 1500I-PROTEGER-CAMPOS-CLA                              
                    THRU 1500F-PROTEGER-CAMPOS-CLA                              
                 PERFORM 1560I-MOSTRAR-CAMPOS-DAT                               
                    THRU 1560F-MOSTRAR-CAMPOS-DAT                               
                 PERFORM 1600I-MOSTRAR-CAMPOS-DA2                               
                    THRU 1600F-MOSTRAR-CAMPOS-DA2                               
                 PERFORM 1220I-EVAL-TECLA-PART2                                 
                    THRU 1220F-EVAL-TECLA-PART2                                 
              WHEN  3                                                           
                 PERFORM 1210I-COMAR-A-PAN-CLA                                  
                    THRU 1210F-COMAR-A-PAN-CLA                                  
                 PERFORM 1230I-COMAR-A-PAN-DAT                                  
                    THRU 1230F-COMAR-A-PAN-DAT                                  
                 PERFORM 1250I-COMAR-A-PAN-DA2                                  
                    THRU 1250F-COMAR-A-PAN-DA2                                  
                 PERFORM 1240I-EVAL-TECLA-CONF                                  
                    THRU 1240F-EVAL-TECLA-CONF                                  
              WHEN OTHER                                                        
                 PERFORM 1190I-INICIALIZAR-PANT1                                
                    THRU 1190F-INICIALIZAR-PANT1                                
                 PERFORM 1200I-EVAL-TECLA-PART1                                 
                    THRU 1200F-EVAL-TECLA-PART1                                 
           END-EVALUATE.                                                        
                                                                                
       MAIN-PROGRAM-FINAL. EXIT.                                                
                                                                                
      *----------------------------------------------------------------         
      * INICIALIZAR EL MAPA DE LA PANTALLA.                                     
      *----------------------------------------------------------------         
       1000I-INICIALIZAR-MAP.                                                   
                                                                                
           MOVE LOW-VALUES TO WS-COMMAREA                                       
           MOVE LOW-VALUE  TO MCSB954I                                  00790097
           MOVE LOW-VALUE  TO MCSB954O                                  00790097
           MOVE -1         TO TIPDOC2L                                          
                                                                                
           PERFORM 1400I-DATE-TIME                                              
              THRU 1400F-DATE-TIME                                              
                                                                                
           MOVE 'INGRESE LOS DATOS Y PRESIONE ENTER' TO                 00820097
                MSSG2O OF MCSB954O                                      00820097
                                                                                
           PERFORM 1190I-INICIALIZAR-PANT1                                      
              THRU 1190F-INICIALIZAR-PANT1                                      
                                                                                
           PERFORM 1300I-SEND-MAP                                               
              THRU 1300F-SEND-MAP                                               
                                                                                
           IF WS-RESP = DFHRESP(NORMAL)                                         
              PERFORM 9000I-RETURN-TRANSID                                      
                 THRU 9000F-RETURN-TRANSID                                      
           ELSE                                                                 
              MOVE 'TRANS. S754 FINALIZADA C/ERROR' TO WS-MAP-MSG               
              PERFORM 9900I-VISUALIZAR-ERROR                                    
                 THRU 9900F-VISUALIZAR-ERROR                                    
           END-IF.                                                              
                                                                                
       1000F-INICIALIZAR-MAP. EXIT.                                             
                                                                                
      *----------------------------------------------------------------         
      * RECIBIR EL MAPA DESDE LA PANTALLA.                                      
      *----------------------------------------------------------------         
       1100I-RECEIVE-MAP.                                                       
                                                                                
           EXEC CICS                                                    00970022
              RECEIVE MAP (WS-MAP-01)                                   00980071
              MAPSET (WS-MAPSET-01)                                     00990071
              INTO   (MCSB954I)                                         01000097
              RESP   (WS-RESP)                                          01010022
            END-EXEC.                                                   01020022
                                                                                
       1100F-RECEIVE-MAP. EXIT.                                                 
                                                                                
      *----------------------------------------------------------------         
      * INICIALIZAR LOS CAMPOS CLAVES Y DE INGRESO DE DATOS.                    
      *----------------------------------------------------------------         
       1190I-INICIALIZAR-PANT1.                                                 
                                                                                
           PERFORM 1520I-DESPROTEGER-CAMPOS-CLA                                 
              THRU 1520F-DESPROTEGER-CAMPOS-CLA.                                
                                                                                
           PERFORM 1540I-OCULTAR-CAMPOS-DAT                                     
              THRU 1540F-OCULTAR-CAMPOS-DAT.                                    
                                                                                
           PERFORM 1590I-OCULTAR-CAMPOS-DA2                                     
              THRU 1590F-OCULTAR-CAMPOS-DA2.                                    
                                                                                
       1190F-INICIALIZAR-PANT1. EXIT.                                           
                                                                                
      *----------------------------------------------------------------         
      * EVALUAR TECLA EN EL INGRESO DE LOS CAMPOS CLAVES DE LA PARTE 1.         
      *----------------------------------------------------------------         
       1200I-EVAL-TECLA-PART1.                                                  
                                                                                
           MOVE DFHDFHI TO TECPF5BF.                                            
                                                                                
           EVALUATE EIBAID                                                      
                                                                                
              WHEN DFHENTER                                                     
                 PERFORM 1510I-PAN-A-COMAR-CLA                                  
                    THRU 1510F-PAN-A-COMAR-CLA                                  
                 PERFORM 2000I-VALIDAR-CAMPOS-CLAVES                            
                    THRU 2000F-VALIDAR-CAMPOS-CLAVES                            
                                                                                
              WHEN DFHPF5                                                       
                                                                                
                 PERFORM 1530I-BLANQUEAR-CAMPOS-CLA                             
                    THRU 1530F-BLANQUEAR-CAMPOS-CLA                             
                 PERFORM 1190I-INICIALIZAR-PANT1                                
                    THRU 1190F-INICIALIZAR-PANT1                                
                 PERFORM 1210I-COMAR-A-PAN-CLA                                  
                    THRU 1210F-COMAR-A-PAN-CLA                                  
                 MOVE -1 TO TIPDOC2L                                            
                 MOVE 1  TO WS-PASO-PANTALLA                                    
                 MOVE 'INGRESE LOS DATOS Y PRESIONE ENTER' TO                   
                      MSSG2O OF MCSB954O                                        
                 PERFORM 9500I-VISUALIZAR-MENSAJE                               
                    THRU 9500F-VISUALIZAR-MENSAJE                               
                                                                                
              WHEN DFHPF12                                                      
                 PERFORM 9999I-VOLVER THRU 9999F-VOLVER                         
                                                                                
              WHEN OTHER                                                        
                 PERFORM 1510I-PAN-A-COMAR-CLA                                  
                    THRU 1510F-PAN-A-COMAR-CLA                                  
                 MOVE -1 TO TIPDOC2L                                            
                 MOVE 1  TO WS-PASO-PANTALLA                                    
                 PERFORM 1190I-INICIALIZAR-PANT1                                
                    THRU 1190F-INICIALIZAR-PANT1                                
                 MOVE 'TECLA PRESIONADA INVALIDA!' TO                           
                      MSSG2O OF MCSB954O                                        
                 PERFORM 9500I-VISUALIZAR-MENSAJE                               
                    THRU 9500F-VISUALIZAR-MENSAJE                               
           END-EVALUATE.                                                        
                                                                                
       1200F-EVAL-TECLA-PART1. EXIT.                                            
                                                                                
      *----------------------------------------------------------------         
      * RESPALDAR LOS CAMPOS CLAVES DESDE LA COMMAREA EN LOS DE INPUT.          
      *----------------------------------------------------------------         
       1210I-COMAR-A-PAN-CLA.                                                   
                                                                                
           MOVE WS-COMAR-TIPDOC  TO TIPDOC2I OF MCSB954I                        
                                    TIPDOC2O OF MCSB954O                        
           MOVE WS-COMAR-NRODOC  TO NRODOC2I OF MCSB954I                        
                                    NRODOC2O OF MCSB954O                        
           MOVE WS-COMAR-CAJA    TO NUMBOX2I OF MCSB954I                        
                                    NUMBOX2O OF MCSB954O.                       
                                                                                
       1210F-COMAR-A-PAN-CLA. EXIT.                                             
                                                                                
      *----------------------------------------------------------------         
      * EVALUAR TECLA EN EL INGRESO DE LOS CAMPOS DE DATOS PARA PARTE 2         
      *----------------------------------------------------------------         
       1220I-EVAL-TECLA-PART2.                                                  
                                                                                
           MOVE DFHDFHI TO TECPF5BF.                                            
                                                                                
           EVALUATE EIBAID                                                      
                                                                                
              WHEN DFHENTER                                                     
                 PERFORM 1510I-PAN-A-COMAR-CLA                                  
                    THRU 1510F-PAN-A-COMAR-CLA                                  
                 PERFORM 1550I-PAN-A-COMAR-DAT                                  
                    THRU 1550F-PAN-A-COMAR-DAT                                  
                 PERFORM 1620I-PAN-A-COMAR-DA2                                  
                    THRU 1620F-PAN-A-COMAR-DA2                                  
                 PERFORM 2100I-VALIDAR-CAMPOS-DA2                               
                    THRU 2100F-VALIDAR-CAMPOS-DA2                               
                                                                                
              WHEN DFHPF5                                                       
                 MOVE WS-LOW-VALUE(1: 5) TO NUECTAI OF MCSB954I                 
                 PERFORM 1510I-PAN-A-COMAR-CLA                                  
                    THRU 1510F-PAN-A-COMAR-CLA                                  
                 PERFORM 1550I-PAN-A-COMAR-DAT                                  
                    THRU 1550F-PAN-A-COMAR-DAT                                  
                 PERFORM 1620I-PAN-A-COMAR-DA2                                  
                    THRU 1620F-PAN-A-COMAR-DA2                                  
                 MOVE -1 TO NUECTAL                                             
                 MOVE 2  TO WS-PASO-PANTALLA                                    
                 MOVE 'INGRESE NUEVO NRO DE CUENTA' TO                          
                      MSSG2O OF MCSB954O                                        
                 PERFORM 9500I-VISUALIZAR-MENSAJE                               
                    THRU 9500F-VISUALIZAR-MENSAJE                               
                                                                                
              WHEN DFHPF12                                                      
                 PERFORM 1520I-DESPROTEGER-CAMPOS-CLA                           
                    THRU 1520F-DESPROTEGER-CAMPOS-CLA                           
                 PERFORM 1540I-OCULTAR-CAMPOS-DAT                               
                    THRU 1540F-OCULTAR-CAMPOS-DAT                               
                 PERFORM 1590I-OCULTAR-CAMPOS-DA2                               
                    THRU 1590F-OCULTAR-CAMPOS-DA2                               
                 PERFORM 1210I-COMAR-A-PAN-CLA                                  
                    THRU 1210F-COMAR-A-PAN-CLA                                  
                 MOVE 1  TO WS-PASO-PANTALLA                                    
                 MOVE -1 TO TIPDOC2L                                            
                 PERFORM 9500I-VISUALIZAR-MENSAJE                               
                    THRU 9500F-VISUALIZAR-MENSAJE                               
                                                                                
              WHEN OTHER                                                        
                 PERFORM 1510I-PAN-A-COMAR-CLA                                  
                    THRU 1510F-PAN-A-COMAR-CLA                                  
                 PERFORM 1550I-PAN-A-COMAR-DAT                                  
                    THRU 1550F-PAN-A-COMAR-DAT                                  
                 PERFORM 1620I-PAN-A-COMAR-DA2                                  
                    THRU 1620F-PAN-A-COMAR-DA2                                  
                 MOVE -1 TO NUECTAL                                             
                 MOVE 2  TO WS-PASO-PANTALLA                                    
                 MOVE 'TECLA PRESIONADA INVALIDA!' TO                           
                      MSSG2O OF MCSB954O                                        
                 PERFORM 9500I-VISUALIZAR-MENSAJE                               
                    THRU 9500F-VISUALIZAR-MENSAJE                               
           END-EVALUATE.                                                        
                                                                                
       1220F-EVAL-TECLA-PART2. EXIT.                                            
                                                                                
      *----------------------------------------------------------------         
      * RESPALDAR LOS CAMPOS DE DATOS DESDE LA COMMAREA EN LOS DE INPUT         
      *----------------------------------------------------------------         
       1230I-COMAR-A-PAN-DAT.                                                   
                                                                                
           MOVE WS-COMAR-NUMCTA     TO NUMCTA2I OF MCSB954I                     
                                       NUMCTA2O OF MCSB954O                     
           MOVE WS-COMAR-TDOCAU     TO TDOCAU3I OF MCSB954I                     
                                       TDOCAU3O OF MCSB954O                     
           MOVE WS-COMAR-NDOCAU     TO NDOCAU3I OF MCSB954I                     
                                       NDOCAU3O OF MCSB954O                     
           MOVE WS-COMAR-PORCOM     TO PORCOM3I OF MCSB954I                     
                                       PORCOM3O OF MCSB954O                     
           MOVE WS-COMAR-DAY        TO DAY2I    OF MCSB954I                     
                                       DAY2O    OF MCSB954O                     
           MOVE WS-COMAR-MONTH      TO MONTH2I  OF MCSB954I                     
                                       MONTH2O  OF MCSB954O                     
           MOVE WS-COMAR-YEAR       TO YEAR2I   OF MCSB954I                     
                                       YEAR2O   OF MCSB954O.                    
       1230F-COMAR-A-PAN-DAT. EXIT.                                             
                                                                                
      *----------------------------------------------------------------         
      * EVALUAR TECLA EN LA CONFIRMACION DE DATOS PARA LA PARTE DE CONF         
      *----------------------------------------------------------------         
       1240I-EVAL-TECLA-CONF.                                                   
                                                                                
           MOVE DFHPROTN TO TECPF5BF                                            
                                                                                
           EVALUATE EIBAID                                                      
                                                                                
              WHEN DFHPF10                                                      
                 PERFORM 1510I-PAN-A-COMAR-CLA                                  
                    THRU 1510F-PAN-A-COMAR-CLA                                  
                 PERFORM 1550I-PAN-A-COMAR-DAT                                  
                    THRU 1550F-PAN-A-COMAR-DAT                                  
                 PERFORM 1620I-PAN-A-COMAR-DA2                                  
                    THRU 1620F-PAN-A-COMAR-DA2                                  
                 PERFORM 3000I-ACTUAL-REL                                       
                    THRU 3000F-ACTUAL-REL                                       
                                                                                
              WHEN DFHPF12                                                      
                 MOVE -1 TO NUECTAL                                             
                 MOVE 2  TO WS-PASO-PANTALLA                                    
                 MOVE DFHDFHI TO TECPF5BF                                       
                 PERFORM 1210I-COMAR-A-PAN-CLA                                  
                    THRU 1210F-COMAR-A-PAN-CLA                                  
                 PERFORM 1230I-COMAR-A-PAN-DAT                                  
                    THRU 1230F-COMAR-A-PAN-DAT                                  
                 PERFORM 1250I-COMAR-A-PAN-DA2                                  
                    THRU 1250F-COMAR-A-PAN-DA2                                  
                 PERFORM 9500I-VISUALIZAR-MENSAJE                               
                    THRU 9500F-VISUALIZAR-MENSAJE                               
              WHEN OTHER                                                        
                 MOVE DFHPROTN TO TECPF5BF                                      
                 PERFORM 1210I-COMAR-A-PAN-CLA                                  
                    THRU 1210F-COMAR-A-PAN-CLA                                  
                 PERFORM 1230I-COMAR-A-PAN-DAT                                  
                    THRU 1230F-COMAR-A-PAN-DAT                                  
                 PERFORM 1250I-COMAR-A-PAN-DA2                                  
                    THRU 1250F-COMAR-A-PAN-DA2                                  
                 MOVE 3  TO WS-PASO-PANTALLA                                    
                 MOVE 'TECLA PRESIONADA INVALIDA!' TO                           
                      MSSG2O OF MCSB954O                                        
                 PERFORM 9500I-VISUALIZAR-MENSAJE                               
                    THRU 9500F-VISUALIZAR-MENSAJE                               
           END-EVALUATE.                                                        
                                                                                
       1240F-EVAL-TECLA-CONF. EXIT.                                             
                                                                        01340022
      *----------------------------------------------------------------         
      * RESPALDAR LOS CAMPOS DE DATOS DESDE LA COMMAREA EN LOS DE INPUT         
      *----------------------------------------------------------------         
       1250I-COMAR-A-PAN-DA2.                                                   
                                                                                
           MOVE WS-COMAR-NUMCTA-NUE TO NUECTAI  OF MCSB954I.                    
                                                                                
       1250F-COMAR-A-PAN-DA2. EXIT.                                             
                                                                                
      *----------------------------------------------------------------         
      * ENVIAR EL MAPA A LA PANTALLA.                                           
      *----------------------------------------------------------------         
       1300I-SEND-MAP.                                                          
                                                                                
           EXEC CICS                                                    00830022
              SEND MAP (WS-MAP-01)                                      00840071
              MAPSET   (WS-MAPSET-01)                                   00850071
              FROM     (MCSB954O)                                       00860097
              LENGTH   (WS-SEND-MAP-LONG)                               00870022
              ERASE                                                     00880022
              FREEKB                                                    00890022
              RESP     (WS-RESP)                                                
              CURSOR                                                            
           END-EXEC.                                                    00900022
                                                                                
       1300F-SEND-MAP. EXIT.                                                    
                                                                                
      *----------------------------------------------------------------         
      * RECUPERAR FECHA Y HORA DEL SISTEMA.                                     
      *----------------------------------------------------------------         
       1400I-DATE-TIME.                                                 01958093
                                                                        01960022
           EXEC CICS ASKTIME                                            01970022
              ABSTIME (WS-ABSTIME)                                      01980022
           END-EXEC.                                                    01990022
                                                                        02000022
           EXEC CICS FORMATTIME                                         02010022
              ABSTIME (WS-ABSTIME)                                      02020022
              DDMMYYYY (WS-FECHA) DATESEP(WS-SEP-DATE)                  02030022
              TIME (WS-HORA) TIMESEP(WS-SEP-HOUR)                       02040022
           END-EXEC.                                                    02050022
                                                                        02060022
           MOVE WS-FECHA TO SYSDAT2O OF MCSB954O.                       02070097
           MOVE WS-HORA  TO SYSTIM2O OF MCSB954O.                       02080022
                                                                                
       1400F-DATE-TIME. EXIT.                                           02090022
                                                                                
      *----------------------------------------------------------------         
      * PROTEGER CAMPOS DE PANTALLA QUE FORMAN LA CLAVE.                        
      *----------------------------------------------------------------         
       1500I-PROTEGER-CAMPOS-CLA.                                               
                                                                                
           MOVE DFHPROTI TO TIPDOC2F                                            
           MOVE DFHPROTI TO NRODOC2F                                            
           MOVE DFHPROTI TO NUMBOX2F.                                           
                                                                                
       1500F-PROTEGER-CAMPOS-CLA. EXIT.                                         
                                                                                
      *----------------------------------------------------------------         
      * RESTARURAR LOS CAMPOS CLAVES DESDE LOS DE INPUT A LA COMMAREA.          
      *----------------------------------------------------------------         
       1510I-PAN-A-COMAR-CLA.                                                   
                                                                                
           MOVE TIPDOC2I OF MCSB954I TO WS-COMAR-TIPDOC                         
           MOVE NRODOC2I OF MCSB954I TO WS-COMAR-NRODOC                         
           MOVE NUMBOX2I OF MCSB954I TO WS-COMAR-CAJA.                          
                                                                                
       1510F-PAN-A-COMAR-CLA. EXIT.                                             
                                                                                
      *----------------------------------------------------------------         
      * DEPROTEGER CAMPOS DE PANTALLA QUE FORMAN LA CLAVE.                      
      *----------------------------------------------------------------         
       1520I-DESPROTEGER-CAMPOS-CLA.                                            
                                                                                
           MOVE DFHDFHI TO TIPDOC2F                                             
           MOVE DFHDFHI TO NRODOC2F                                             
           MOVE DFHDFHI TO NUMBOX2F.                                            
                                                                                
       1520F-DESPROTEGER-CAMPOS-CLA. EXIT.                                      
                                                                                
      *----------------------------------------------------------------         
      * BLANQUEAR CAMPOS DE DATOS DE PANTALLA.                                  
      *----------------------------------------------------------------         
       1530I-BLANQUEAR-CAMPOS-CLA.                                              
                                                                                
           MOVE WS-LOW-VALUE(1: 2)  TO WS-COMAR-TIPDOC                          
           MOVE WS-LOW-VALUE(1: 11) TO WS-COMAR-NRODOC                          
           MOVE WS-LOW-VALUE(1: 3)  TO WS-COMAR-CAJA.                           
                                                                                
       1530F-BLANQUEAR-CAMPOS-CLA. EXIT.                                        
                                                                                
      *----------------------------------------------------------------         
      * OCULTAR CAMPOS DE DATOS DE PANTALLA.                                    
      *----------------------------------------------------------------         
       1540I-OCULTAR-CAMPOS-DAT.                                                
                                                                                
           MOVE DFHPROTN TO NROCTA2F                                            
           MOVE DFHPROTN TO NUMCTA2F                                            
           MOVE DFHPROTN TO TDOCAU2F                                            
           MOVE DFHPROTN TO TDOCAU3F                                            
           MOVE DFHPROTN TO NDOCAUF                                             
           MOVE DFHPROTN TO NDOCAU2F                                            
           MOVE DFHPROTN TO NDOCAU3F                                            
           MOVE DFHPROTN TO PORCOM2F                                            
           MOVE DFHPROTN TO PORCOM3F                                            
           MOVE DFHPROTN TO DIA2F                                               
           MOVE DFHPROTN TO DAY2F                                               
           MOVE DFHPROTN TO MES2F                                               
           MOVE DFHPROTN TO MONTH2F                                             
           MOVE DFHPROTN TO ANIO2F                                              
           MOVE DFHPROTN TO YEAR2F.                                             
                                                                                
       1540F-OCULTAR-CAMPOS-DAT. EXIT.                                          
                                                                                
      *----------------------------------------------------------------         
      * RESTARURAR LOS CAMPOS DE DATOS DESDE LOS DE INPUT A LA COMMAREA         
      *----------------------------------------------------------------         
       1550I-PAN-A-COMAR-DAT.                                                   
                                                                                
           MOVE NUMCTA2I OF MCSB954I TO WS-COMAR-NUMCTA                         
           MOVE TDOCAU3I OF MCSB954I TO WS-COMAR-TDOCAU                         
           MOVE NDOCAU3I OF MCSB954I TO WS-COMAR-NDOCAU                         
           MOVE PORCOM3I OF MCSB954I TO WS-COMAR-PORCOM                         
           MOVE DAY2I    OF MCSB954I TO WS-COMAR-DAY                            
           MOVE MONTH2I  OF MCSB954I TO WS-COMAR-MONTH                          
           MOVE YEAR2I   OF MCSB954I TO WS-COMAR-YEAR.                          
                                                                                
       1550F-PAN-A-COMAR-DAT. EXIT.                                             
                                                                                
      *----------------------------------------------------------------         
      * VISUALIZAR CAMPOS DE DATOS DE PANTALLA.                                 
      *----------------------------------------------------------------         
       1560I-MOSTRAR-CAMPOS-DAT.                                                
                                                                                
           MOVE DFHDFHI TO NROCTA2F                                             
           MOVE DFHDFHI TO NUMCTA2F                                             
           MOVE DFHDFHI TO TDOCAU2F                                             
           MOVE DFHDFHI TO TDOCAU3F                                             
           MOVE DFHDFHI TO NDOCAUF                                              
           MOVE DFHDFHI TO NDOCAU2F                                             
           MOVE DFHDFHI TO NDOCAU3F                                             
           MOVE DFHDFHI TO PORCOM2F                                             
           MOVE DFHDFHI TO PORCOM3F                                             
           MOVE DFHDFHI TO DIA2F                                                
           MOVE DFHDFHI TO DAY2F                                                
           MOVE DFHDFHI TO MES2F                                                
           MOVE DFHDFHI TO MONTH2F                                              
           MOVE DFHDFHI TO ANIO2F                                               
           MOVE DFHDFHI TO YEAR2F                                               
           MOVE DFHDFHI TO NUECUEF.                                             
                                                                                
       1560F-MOSTRAR-CAMPOS-DAT. EXIT.                                          
                                                                                
      *----------------------------------------------------------------         
      * BLANQUEAR CAMPOS DE DATOS NUEVOS DE PANTALLA.                           
      *----------------------------------------------------------------         
       1570I-BLANQUEAR-CAMPOS-DA2.                                              
                                                                                
           MOVE WS-LOW-VALUE(1: 5)  TO WS-COMAR-NUMCTA-NUE.                     
                                                                                
       1570F-BLANQUEAR-CAMPOS-DA2. EXIT.                                        
                                                                                
      *----------------------------------------------------------------         
      * PROTEGER CAMPOS DE DATOS DE PANTALLA.                                   
      *----------------------------------------------------------------         
       1580I-PROTEGER-CAMPOS-DAT.                                               
                                                                                
           MOVE DFHPROTI TO NROCTAF                                             
           MOVE DFHPROTI TO NUMCTAF                                             
           MOVE DFHPROTI TO TDOCAUF                                             
           MOVE DFHPROTI TO TDOCAUTF                                            
           MOVE DFHPROTI TO NDOCAUF                                             
           MOVE DFHPROTI TO NDOCAUTF                                            
           MOVE DFHPROTI TO PORCOMF                                             
           MOVE DFHPROTI TO PORCOMIF                                            
           MOVE DFHPROTI TO DIAF                                                
           MOVE DFHPROTI TO DAYF                                                
           MOVE DFHPROTI TO MESF                                                
           MOVE DFHPROTI TO MONTHF                                              
           MOVE DFHPROTI TO ANIOF                                               
           MOVE DFHPROTI TO YEARF.                                              
                                                                                
       1580F-PROTEGER-CAMPOS-DAT. EXIT.                                         
                                                                                
      *----------------------------------------------------------------         
      * OCULTAR CAMPOS DE DATOS NUEVOS DE PANTALLA.                             
      *----------------------------------------------------------------         
       1590I-OCULTAR-CAMPOS-DA2.                                                
                                                                                
           MOVE DFHPROTN TO NUECUEF                                             
           MOVE DFHPROTN TO NUECTAF.                                            
                                                                                
       1590F-OCULTAR-CAMPOS-DA2. EXIT.                                          
                                                                                
      *----------------------------------------------------------------         
      * VISUALIZAR CAMPOS DE DATOS NUEVOS DE PANTALLA.                          
      *----------------------------------------------------------------         
       1600I-MOSTRAR-CAMPOS-DA2.                                                
                                                                                
           MOVE DFHDFHI TO NUECUEF.                                             
           MOVE DFHDFHI TO NUECTAF.                                             
                                                                                
       1600F-MOSTRAR-CAMPOS-DA2. EXIT.                                          
                                                                                
      *----------------------------------------------------------------         
      * PROTEGER CAMPOS DE DATOS NUEVOS  DE PANTALLA.                           
      *----------------------------------------------------------------         
       1610I-PROTEGER-CAMPOS-DA2.                                               
                                                                                
           MOVE DFHPROTI TO NUECUEF                                             
           MOVE DFHPROTI TO NUECTAF.                                            
                                                                                
       1610F-PROTEGER-CAMPOS-DA2. EXIT.                                         
                                                                                
      *----------------------------------------------------------------         
      * RESTARURAR LOS CAMPOS DE DATOS DESDE LOS DE INPUT A LA COMMAREA         
      *----------------------------------------------------------------         
       1620I-PAN-A-COMAR-DA2.                                                   
                                                                                
           MOVE NUECTAI  OF MCSB954I TO WS-COMAR-NUMCTA-NUE.                    
                                                                                
       1620F-PAN-A-COMAR-DA2. EXIT.                                             
                                                                                
      *----------------------------------------------------------------         
      * VALIDAR CAMPOS CLAVES DE PANTALLA.                                      
      *----------------------------------------------------------------         
       2000I-VALIDAR-CAMPOS-CLAVES.                                             
                                                                                
           MOVE TIPDOC2I OF MCSB954I TO WS-TIP-DOC                              
                                                                                
           IF (WS-TIP-DOC NOT = 'DU') AND                                       
              (WS-TIP-DOC NOT = 'PA') AND                                       
              (WS-TIP-DOC NOT = 'PE')                                           
              MOVE 'TIPO DE DOCUMENTO INVALIDO!' TO                             
                   MSSG2O OF MCSB954O                                           
              MOVE -1 TO TIPDOC2L                                               
              PERFORM 9500I-VISUALIZAR-MENSAJE                                  
                 THRU 9500F-VISUALIZAR-MENSAJE                                  
           END-IF                                                               
                                                                                
           IF NRODOC2I OF MCSB954I NOT NUMERIC OR                               
              NRODOC2I OF MCSB954I = ZEROS                                      
              MOVE 'NUMERO DE DOCUMENTO INVALIDO!' TO                           
                   MSSG2O OF MCSB954O                                           
              MOVE -1 TO NRODOC2L                                               
              PERFORM 9500I-VISUALIZAR-MENSAJE                                  
                 THRU 9500F-VISUALIZAR-MENSAJE                                  
           END-IF                                                               
                                                                                
           MOVE NUMBOX2I OF MCSB954I TO CR-NRO-CAJA                             
                                                                                
           IF NUMBOX2I OF MCSB954I NOT NUMERIC OR                               
              NUMBOX2I OF MCSB954I IS EQUAL SPACES                              
              MOVE 'NUMERO CAJA INVALIDO!' TO                                   
                   MSSG2O OF MCSB954O                                           
              MOVE -1 TO NUMBOX2L                                               
              PERFORM 9500I-VISUALIZAR-MENSAJE                                  
                 THRU 9500F-VISUALIZAR-MENSAJE                                  
           END-IF                                                               
                                                                                
           PERFORM 8000I-LEER-RELACION                                          
              THRU 8000F-LEER-RELACION                                          
                                                                                
           EVALUATE WS-RESP                                                     
                                                                                
              WHEN DFHRESP(NORMAL)                                              
                                                                                
                 MOVE CR-NRO-CUENTA      TO NUMCTA2I OF MCSB954I                
                 MOVE CR-AUT-TDOC        TO TDOCAU3I OF MCSB954I                
                 MOVE CR-AUT-NDOC        TO NDOCAU3I OF MCSB954I                
                 MOVE CR-PORC-BONIF-COMI TO PORCOM3I OF MCSB954I                
                                                                                
                 MOVE CR-FECHA-ALTA      TO WS-FECHA-AAAAMMDD                   
                 MOVE WS-AAAAMMDD-ANIO   TO YEAR2I  OF MCSB954I                 
                 MOVE WS-AAAAMMDD-MES    TO MONTH2I OF MCSB954I                 
                 MOVE WS-AAAAMMDD-DIA    TO DAY2I   OF MCSB954I                 
                                                                                
                 PERFORM 1500I-PROTEGER-CAMPOS-CLA                              
                    THRU 1500F-PROTEGER-CAMPOS-CLA                              
                                                                                
                 PERFORM 1560I-MOSTRAR-CAMPOS-DAT                               
                    THRU 1560F-MOSTRAR-CAMPOS-DAT                               
                                                                                
                 PERFORM 1600I-MOSTRAR-CAMPOS-DA2                               
                    THRU 1600F-MOSTRAR-CAMPOS-DA2                               
                                                                                
                 PERFORM 1550I-PAN-A-COMAR-DAT                                  
                    THRU 1550F-PAN-A-COMAR-DAT                                  
                                                                                
                 PERFORM 1620I-PAN-A-COMAR-DA2                                  
                    THRU 1620F-PAN-A-COMAR-DA2                                  
                                                                                
                 PERFORM 1570I-BLANQUEAR-CAMPOS-DA2                             
                    THRU 1570F-BLANQUEAR-CAMPOS-DA2                             
                                                                                
                 MOVE 'INGRESE NUEVO NRO DE CUENTA' TO                          
                      MSSG2O OF MCSB954O                                        
                                                                                
                 MOVE -1 TO NUECTAL                                             
                 MOVE 2  TO WS-PASO-PANTALLA                                    
                                                                                
                 PERFORM 9500I-VISUALIZAR-MENSAJE                               
                    THRU 9500F-VISUALIZAR-MENSAJE                               
                                                                                
              WHEN DFHRESP(NOTFND)                                              
                                                                                
                 MOVE 'RELACION INEXISTENTE' TO                                 
                      MSSG2O OF MCSB954O                                        
                                                                                
                 MOVE -1 TO TIPDOC2L                                            
                                                                                
                 PERFORM 9500I-VISUALIZAR-MENSAJE                               
                    THRU 9500F-VISUALIZAR-MENSAJE                               
                                                                                
              WHEN OTHER                                                        
                                                                                
                 MOVE 'PROBLEMA CON ARCHIVO RELACCS' TO                         
                      MSSG2O OF MCSB954O                                        
                                                                                
                 MOVE -1 TO TIPDOC2L                                            
                 MOVE 2  TO WS-PASO-PANTALLA                                    
                                                                                
                 PERFORM 9500I-VISUALIZAR-MENSAJE                               
                    THRU 9500F-VISUALIZAR-MENSAJE                               
                                                                                
           END-EVALUATE.                                                        
                                                                                
       2000F-VALIDAR-CAMPOS-CLAVES. EXIT.                                       
                                                                                
      *----------------------------------------------------------------         
      * VALIDAR CAMPOS DE DATOS DE PANTALLA.                                    
      *----------------------------------------------------------------         
       2100I-VALIDAR-CAMPOS-DA2.                                                
                                                                                
           PERFORM 1510I-PAN-A-COMAR-CLA                                        
              THRU 1510F-PAN-A-COMAR-CLA                                        
           PERFORM 1550I-PAN-A-COMAR-DAT                                        
              THRU 1550F-PAN-A-COMAR-DAT                                        
           PERFORM 1620I-PAN-A-COMAR-DA2                                        
              THRU 1620F-PAN-A-COMAR-DA2                                        
                                                                                
           IF NUECTAI IS NOT NUMERIC OR                                 01941486
              NUECTAI = ZEROS                                           01947091
              MOVE 'NUMERO DE CUENTA INVALIDO!' TO                              
                   MSSG2O OF MCSB954O                                           
              MOVE -1 TO NUECTAL                                                
              PERFORM 9500I-VISUALIZAR-MENSAJE                                  
                 THRU 9500F-VISUALIZAR-MENSAJE                                  
           END-IF                                                               
                                                                                
           MOVE DFHPROTN TO TECPF5BF                                            
                                                                                
           MOVE 3  TO WS-PASO-PANTALLA.                                         
           MOVE 'PRESIONE PF10 PARA CONFIRMAR' TO                               
                MSSG2O OF MCSB954O                                              
                                                                                
           PERFORM 9500I-VISUALIZAR-MENSAJE                                     
              THRU 9500F-VISUALIZAR-MENSAJE.                                    
                                                                                
       2100F-VALIDAR-CAMPOS-DA2. EXIT.                                          
                                                                        01800022
      *----------------------------------------------------------------         
      * REGRABAR ARCHIVO MAESTRO DE RELACIONES.                                 
      *----------------------------------------------------------------         
       3000I-ACTUAL-REL.                                                        
                                                                                
           PERFORM 8000I-LEER-RELACION                                          
              THRU 8000F-LEER-RELACION                                          
                                                                                
           EVALUATE WS-RESP                                                     
              WHEN DFHRESP(NORMAL)                                              
                                                                                
                 MOVE WS-COMAR-NUMCTA-NUE TO CR-NRO-CUENTA              01954891
                                                                                
                 PERFORM 8100I-REW-RELA                                         
                    THRU 8100F-REW-RELA                                         
                                                                                
                 IF WS-RESP = DFHRESP (NORMAL)                          01956093
      ***************************************************                       
      *  OJO ES PARA PROBAR PARA NO ARRUINAR LOS DATOS                          
      *  UNA VEZ HECHO CAMBIAR EL ROLLBACK POR COMMIT                           
      *--------------------------------------------------                       
                    PERFORM 9100I-PROCESO-COMMIT                                
                       THRU 9100F-PROCESO-COMMIT                                
      *             PERFORM 9120I-PROCESO-ROLLBACK                              
      *                THRU 9120F-PROCESO-ROLLBACK                              
      ***************************************************                       
                    MOVE 'MODIFIC. SOLICITADA SE REALIZO EXITOSAMENTE'  01956397
                         TO MSSG2O OF MCSB954O                          01956397
                    MOVE -1 TO TIPDOC2L                                         
                    MOVE 1  TO WS-PASO-PANTALLA                                 
                    MOVE DFHDFHI TO TECPF5F                                     
                    PERFORM 1530I-BLANQUEAR-CAMPOS-CLA                          
                       THRU 1530F-BLANQUEAR-CAMPOS-CLA                          
                    PERFORM 1570I-BLANQUEAR-CAMPOS-DA2                          
                       THRU 1570F-BLANQUEAR-CAMPOS-DA2                          
                    PERFORM 1570I-BLANQUEAR-CAMPOS-DA2                          
                       THRU 1570F-BLANQUEAR-CAMPOS-DA2                          
                    PERFORM 1520I-DESPROTEGER-CAMPOS-CLA                        
                       THRU 1520F-DESPROTEGER-CAMPOS-CLA                        
                    PERFORM 1210I-COMAR-A-PAN-CLA                               
                       THRU 1210F-COMAR-A-PAN-CLA                               
                    PERFORM 1230I-COMAR-A-PAN-DAT                               
                       THRU 1230F-COMAR-A-PAN-DAT                               
                    PERFORM 1250I-COMAR-A-PAN-DA2                               
                       THRU 1250F-COMAR-A-PAN-DA2                               
                    PERFORM 1540I-OCULTAR-CAMPOS-DAT                            
                       THRU 1540F-OCULTAR-CAMPOS-DAT                            
                    PERFORM 1590I-OCULTAR-CAMPOS-DA2                            
                       THRU 1590F-OCULTAR-CAMPOS-DA2                            
                    PERFORM 9500I-VISUALIZAR-MENSAJE                            
                       THRU 9500F-VISUALIZAR-MENSAJE                            
                 ELSE                                                   01956493
                    MOVE 'ERROR: ' TO MSSG2O OF MCSB954O(1: 7)                  
                    MOVE WS-RESP   TO MSSG2O OF MCSB954O(9: 4)                  
                    MOVE "/"       TO MSSG2O OF MCSB954O(14: 1)                 
                    MOVE WS-RESP2  TO MSSG2O OF MCSB954O(17: 4)                 
                    PERFORM 9950I-VOLVER-CON-ERROR                              
                       THRU 9950F-VOLVER-CON-ERROR                              
                 END-IF                                                 01956693
              WHEN OTHER                                                        
                 MOVE 'ERROR READ FOR UPDATE' TO MSSG2O OF MCSB954O             
                 PERFORM 9950I-VOLVER-CON-ERROR                                 
                    THRU 9950F-VOLVER-CON-ERROR                                 
           END-EVALUATE.                                                        
                                                                                
       3000F-ACTUAL-REL. EXIT.                                                  
                                                                                
      *----------------------------------------------------------------         
      * LEER ARCHIVO DE RELACIONES.                                             
      *----------------------------------------------------------------         
       8000I-LEER-RELACION.                                                     
                                                                                
           MOVE LENGTH OF CR-RELA TO WS-DATASET-RELA-LEN.                       
                                                                                
           EXEC CICS  READ                                                      
              UPDATE                                                            
              DATASET (WS-DATASET-RELA)                                         
              RIDFLD  (WS-COMMAREA-CLAVE)                                       
              INTO    (CR-RELA)                                                 
              LENGTH  (WS-DATASET-RELA-LEN)                                     
              EQUAL                                                             
              RESP    (WS-RESP)                                                 
              RESP2   (WS-RESP2)                                                
           END-EXEC.                                                            
                                                                                
       8000F-LEER-RELACION. EXIT.                                               
                                                                                
      *----------------------------------------------------------------         
      * ACTUALIZAR ARCHIVO DE RELACIONES.                                       
      *----------------------------------------------------------------         
       8100I-REW-RELA.                                                          
                                                                                
           MOVE LENGTH OF CR-RELA TO WS-DATASET-RELA-LEN.                       
                                                                                
           EXEC CICS REWRITE                                                    
              FILE   (WS-DATASET-RELA)                                          
              FROM   (CR-RELA)                                                  
              LENGTH (WS-DATASET-RELA-LEN)                                      
              RESP   (WS-RESP)                                                  
              RESP2  (WS-RESP2)                                                 
           END-EXEC.                                                            
                                                                                
       8100F-REW-RELA. EXIT.                                                    
                                                                                
      *----------------------------------------------------------------         
      * PROCESO PARA UTILIZAR EL MODO PRE-CONVERSACIONAL.                       
      *----------------------------------------------------------------         
       9000I-RETURN-TRANSID.                                                    
                                                                                
           MOVE LENGTH OF WS-COMMAREA TO WS-COMAR-LONG.                         
                                                                                
           EXEC CICS                                                            
              RETURN                                                            
              TRANSID  ('S754')                                                 
              COMMAREA (WS-COMMAREA)                                            
              LENGTH(WS-COMAR-LONG)                                             
           END-EXEC.                                                            
                                                                                
       9000F-RETURN-TRANSID. EXIT.                                              
                                                                                
      *----------------------------------------------------------------         
      * PROCESO COMMIT.                                                         
      *----------------------------------------------------------------         
       9100I-PROCESO-COMMIT.                                                    
                                                                                
           EXEC CICS                                                            
              SYNCPOINT                                                         
           END-EXEC.                                                            
                                                                                
       9100F-PROCESO-COMMIT. EXIT.                                              
                                                                                
      *----------------------------------------------------------------         
      * PROCESO ROLLBACK.                                                       
      *----------------------------------------------------------------         
       9120I-PROCESO-ROLLBACK.                                                  
                                                                                
           EXEC CICS SYNCPOINT                                                  
              ROLLBACK                                                          
           END-EXEC.                                                            
                                                                                
       9120F-PROCESO-ROLLBACK. EXIT.                                            
                                                                                
      *----------------------------------------------------------------         
      * VISUALIZAR MENSAJE EN PANTALLA.                                         
      *----------------------------------------------------------------         
       9500I-VISUALIZAR-MENSAJE.                                                
                                                                                
           PERFORM 1400I-DATE-TIME                                              
              THRU 1400F-DATE-TIME                                              
                                                                                
           MOVE LENGTH OF MCSB954O TO WS-SEND-MAP-LONG                          
                                                                                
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
                                                                                
           MOVE WS-MAP-MSG TO MSSG2O OF MCSB954O                                
                                                                                
           EXEC CICS                                                            
              SEND TEXT                                                         
              FROM (WS-MAP-MSG)                                                 
           END-EXEC.                                                            
                                                                                
       9900F-VISUALIZAR-ERROR. EXIT.                                            
                                                                                
      *----------------------------------------------------------------         
      * PROCESO PARA VOLVER CON ERROR AL GRABAR, ACTUALIZAR, ETC.               
      *----------------------------------------------------------------         
       9950I-VOLVER-CON-ERROR.                                                  
                                                                                
           MOVE 1  TO WS-PASO-PANTALLA                                          
           MOVE DFHDFHI TO TECPF5BF                                             
                                                                                
           PERFORM 9500I-VISUALIZAR-MENSAJE                                     
              THRU 9500F-VISUALIZAR-MENSAJE.                                    
                                                                                
       9950F-VOLVER-CON-ERROR. EXIT.                                            
                                                                                
      *----------------------------------------------------------------         
      * PROCESO PARA VOLVER CON PF12.                                           
      *----------------------------------------------------------------         
       9999I-VOLVER.                                                            
                                                                                
           EXEC CICS                                                            
              SEND CONTROL ERASE                                                
           END-EXEC                                                             
                                                                                
           EXEC CICS XCTL                                                       
                PROGRAM ('PCSAXT54')                                            
           END-EXEC.                                                            
                                                                                
       9999F-VOLVER. EXIT.                                                      
                                                                                

