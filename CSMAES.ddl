      ******************************************************************
      * DCLGEN TABLE(ALU0054.CSMAES)                                   *
      *        LIBRARY(ALU0054.CURSOS.COPYLIB(CSMAES))                 *
      *        ACTION(REPLACE)                                         *
      *        LANGUAGE(COBOL)                                         *
      *        NAMES(MA-)                                              *
      *        STRUCTURE(CS-MAES-REG)                                  *
      *        QUOTE                                                   *
      *        LABEL(YES)                                              *
      *        COLSUFFIX(YES)                                          *
      * ... IS THE DCLGEN COMMAND THAT MADE THE FOLLOWING STATEMENTS   *
      ******************************************************************
           EXEC SQL DECLARE ALU0054.CSMAES TABLE
           ( CS_NRO_CAJA                    DECIMAL(3, 0) NOT NULL,
             CS_TIP_CAJA                    CHAR(3) NOT NULL,
             CS_MARCA_ACTIVA                CHAR(1) NOT NULL,
             CS_ID_LLAVE                    CHAR(5) NOT NULL
           ) END-EXEC.
      ******************************************************************
      * COBOL DECLARATION FOR TABLE ALU0054.CSMAES                     *
      ******************************************************************
       01  CS-MAES-REG.
      *    *************************************************************
      *                       CS_NRO_CAJA
           10 MA-CS-NRO-CAJA       PIC S9(3)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_TIP_CAJA
           10 MA-CS-TIP-CAJA       PIC X(3).
      *    *************************************************************
      *                       CS_MARCA_ACTIVA
           10 MA-CS-MARCA-ACTIVA   PIC X(1).
      *    *************************************************************
      *                       CS_ID_LLAVE
           10 MA-CS-ID-LLAVE       PIC X(5).
      ******************************************************************
      * THE NUMBER OF COLUMNS DESCRIBED BY THIS DECLARATION IS 4       *
      ******************************************************************
