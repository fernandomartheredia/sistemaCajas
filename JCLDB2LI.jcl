//ALU0054J JOB CLASS=A,MSGCLASS=O,MSGLEVEL=(1,1),NOTIFY=&SYSUID,                
//             TIME=(,5)                                                        
//JOBLIB  DD DSN=DSN910.SDSNLOAD,DISP=SHR                               00020002
//        DD DSN=ALU0054.CURSOS.PGMLIB,DISP=SHR                                 
//        DD DSN=ALU9999.CURSOS.PGMLIB,DISP=SHR                                 
//*       DD DSN=ALU9999.CURSOS.PGMLIB,DISP=SHR                                 
//***************************************************************               
//* EJECUTAR STEP1 SOLO LA PRIMERA VEZ PARA DEFINIR SALIDS      *               
//***************************************************************               
//STEP0    EXEC PGM=IDCAMS,COND=(8,LT)                                          
//SYSPRINT DD SYSOUT=*                                                          
//SYSIN    DD *                                                                 
           DELETE   ALU0054.LIQUIDA.DB2                                         
           DELETE   ALU0054.LISTADO.DB2.LIQ                                     
           DELETE   ALU0054.IMPRESS.DB2.LIQ                                     
           SET   MAXCC= 0                                                       
                                                                                
//*                                                                             
//*STEP1    EXEC PGM=IEFBR14                                                    
//*DD1      DD DSN=ALU0054.CURSOS.DB2.SALIDA,UNIT=SYSDA,VOL=SER=ZASYS1,         
//*            DCB=(LRECL=80,BLKSIZE=8000,RECFM=FB),                            
//*            SPACE=(TRK,(1,1),RLSE),DISP=(,CATLG)                             
//*                                                                             
//***************************************************************               
//*      EJECUTAR PROGRAMA COBOL CON SQL EMBEBIDO               *               
//***************************************************************               
//*                                                                             
//STEP2    EXEC PGM=IKJEFT01,DYNAMNBR=20,COND=(4,LT)                    00030002
//SYSTSPRT DD SYSOUT=*                                                          
//*DDCLIEN  DD DSN=ALU0054.CLIENTE.KSDS.VSAM,DISP=SHR                           
//DDLIQUI  DD DSN=ALU0054.LIQUIDA.DB2,                                          
//            DISP=(NEW,CATLG,CATLG),                                           
//            UNIT=SYSDA,VOL=SER=ZASWO1,                                        
//            DCB=(LRECL=80,BLKSIZE=8000,RECFM=FB),                             
//            SPACE=(TRK,(1,1),RLSE)                                            
//DDLISTA  DD DSN=ALU0054.LISTADO.DB2.LIQ,                                      
//            DISP=(NEW,CATLG,CATLG),                                           
//            UNIT=SYSDA,VOL=SER=ZASWO1,                                        
//            DCB=(LRECL=80,BLKSIZE=8000,RECFM=FB),                             
//            SPACE=(TRK,(1,1),RLSE)                                            
//DDIMPRE  DD DSN=ALU0054.IMPRESS.DB2.LIQ,                                      
//            DISP=(NEW,CATLG,CATLG),                                           
//            UNIT=SYSDA,VOL=SER=ZASWO1,                                        
//            DCB=(LRECL=133,BLKSIZE=13300,RECFM=FB),                           
//            SPACE=(TRK,(1,1),RLSE)                                            
//*SYSTSPRT DD SYSOUT=*                                                 00040002
//SYSOUT   DD SYSOUT=*                                                          
//SYSTSIN  DD *                                                         00050002
  DSN SYSTEM(DB9G)                                                      00060002
  RUN  PROGRAM(CSLIQDB2) PLAN(CSLIQDB2) +                               00554000
      LIB('ALU0054.CURSOS.PGMLIB')                                      00560000
  END                                                                   00085007
//SYSPRINT DD SYSOUT=*                                                  00090002
//SYSUDUMP DD SYSOUT=*                                                  00100002
//SYSIN    DD *                                                         00110002
2                                                                               
//                                                                              

