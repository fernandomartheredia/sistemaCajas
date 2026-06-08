      ******************************************************************
      * DCLGEN TABLE(ALU0054.CSOBSERV)                                 *
      *        LIBRARY(ALU0054.CURSOS.COPYLIB(CSOBSERV))               *
      *        ACTION(REPLACE)                                         *
      *        LANGUAGE(COBOL)                                         *
      *        NAMES(OB-)                                              *
      *        STRUCTURE(CS-OBSERV-REG)                                *
      *        QUOTE                                                   *
      *        LABEL(YES)                                              *
      *        COLSUFFIX(YES)                                          *
      * ... IS THE DCLGEN COMMAND THAT MADE THE FOLLOWING STATEMENTS   *
      ******************************************************************
           EXEC SQL DECLARE ALU0054.CSOBSERV TABLE
           ( CS_TIP_CAJA                    CHAR(3) NOT NULL,
             CS_ANCHO                       DECIMAL(2, 0) NOT NULL,
             CS_ALTO                        DECIMAL(2, 0) NOT NULL,
             CS_PROFU                       DECIMAL(2, 0) NOT NULL,
             CS_COMI                        DECIMAL(11, 2) NOT NULL,
             CS_SEGURO                      DECIMAL(11, 2) NOT NULL,
             CS_COSTO_LLAVE                 DECIMAL(11, 2) NOT NULL,
             CS_UBICACION_I                 DECIMAL(3, 0) NOT NULL,
             CS_UBICACION_F                 DECIMAL(3, 0) NOT NULL
           ) END-EXEC.
      ******************************************************************
      * COBOL DECLARATION FOR TABLE ALU0054.CSOBSERV                   *
      ******************************************************************
       01  CS-OBSERV-REG.
      *    *************************************************************
      *                       CS_TIP_CAJA
           10 OB-CS-TIP-CAJA       PIC X(3).
      *    *************************************************************
      *                       CS_ANCHO
           10 OB-CS-ANCHO          PIC S9(2)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_ALTO
           10 OB-CS-ALTO           PIC S9(2)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_PROFU
           10 OB-CS-PROFU          PIC S9(2)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_COMI
           10 OB-CS-COMI           PIC S9(9)V9(2) USAGE COMP-3.
      *    *************************************************************
      *                       CS_SEGURO
           10 OB-CS-SEGURO         PIC S9(9)V9(2) USAGE COMP-3.
      *    *************************************************************
      *                       CS_COSTO_LLAVE
           10 OB-CS-COSTO-LLAVE    PIC S9(9)V9(2) USAGE COMP-3.
      *    *************************************************************
      *                       CS_UBICACION_I
           10 OB-CS-UBICACION-I    PIC S9(3)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_UBICACION_F
           10 OB-CS-UBICACION-F    PIC S9(3)V USAGE COMP-3.
      ******************************************************************
      * THE NUMBER OF COLUMNS DESCRIBED BY THIS DECLARATION IS 9       *
      ******************************************************************
