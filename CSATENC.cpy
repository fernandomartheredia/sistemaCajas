      ******************************************************************        
      * DCLGEN TABLE(ALU0054.CSATENC)                                  *        
      *        LIBRARY(ALU0054.CURSOS.COPYLIB(CSATENC))                *        
      *        ACTION(REPLACE)                                         *        
      *        LANGUAGE(COBOL)                                         *        
      *        NAMES(AT-)                                              *        
      *        STRUCTURE(CS-ATENC-REG)                                 *        
      *        QUOTE                                                   *        
      *        LABEL(YES)                                              *        
      *        COLSUFFIX(YES)                                          *        
      * ... IS THE DCLGEN COMMAND THAT MADE THE FOLLOWING STATEMENTS   *        
      ******************************************************************        
           EXEC SQL DECLARE ALU0054.CSATENC TABLE                               
           ( CS_NRO_CAJA                    DECIMAL(3, 0) NOT NULL,             
             CS_FECHA_INGRESO               DATE NOT NULL,                      
             CS_HORA_INGRESO                TIME NOT NULL,                      
             CS_TIP_DOC                     CHAR(2) NOT NULL,                   
             CS_NRO_DOC                     DECIMAL(11, 0) NOT NULL,            
             CS_TIP_TITULARIDAD             CHAR(1) NOT NULL,                   
             CS_HORA_SALIDA                 TIME NOT NULL                       
           ) END-EXEC.                                                          
      ******************************************************************        
      * COBOL DECLARATION FOR TABLE ALU0054.CSATENC                    *        
      ******************************************************************        
       01  CS-ATENC-REG.                                                        
      *    *************************************************************        
      *                       CS_NRO_CAJA                                       
           10 AT-CS-NRO-CAJA       PIC S9(3)V USAGE COMP-3.                     
      *    *************************************************************        
      *                       CS_FECHA_INGRESO                                  
           10 AT-CS-FECHA-INGRESO  PIC X(10).                                   
      *    *************************************************************        
      *                       CS_HORA_INGRESO                                   
           10 AT-CS-HORA-INGRESO   PIC X(8).                                    
      *    *************************************************************        
      *                       CS_TIP_DOC                                        
           10 AT-CS-TIP-DOC        PIC X(2).                                    
      *    *************************************************************        
      *                       CS_NRO_DOC                                        
           10 AT-CS-NRO-DOC        PIC S9(11)V USAGE COMP-3.                    
      *    *************************************************************        
      *                       CS_TIP_TITULARIDAD                                
           10 AT-CS-TIP-TITULARIDAD                                             
              PIC X(1).                                                         
      *    *************************************************************        
      *                       CS_HORA_SALIDA                                    
           10 AT-CS-HORA-SALIDA    PIC X(8).                                    
      ******************************************************************        
      * THE NUMBER OF COLUMNS DESCRIBED BY THIS DECLARATION IS 7       *        
      ******************************************************************        

