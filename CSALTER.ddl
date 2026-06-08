      ******************************************************************
      * DCLGEN TABLE(ALU0054.CSALTER)                                  *
      *        LIBRARY(ALU0054.CURSOS.COPYLIB(CSALTER))                *
      *        ACTION(REPLACE)                                         *
      *        LANGUAGE(COBOL)                                         *
      *        NAMES(AL-)                                              *
      *        STRUCTURE(CS-ALTER-REG)                                 *
      *        QUOTE                                                   *
      *        LABEL(YES)                                              *
      *        COLSUFFIX(YES)                                          *
      * ... IS THE DCLGEN COMMAND THAT MADE THE FOLLOWING STATEMENTS   *
      ******************************************************************
           EXEC SQL DECLARE ALU0054.CSALTER TABLE
           ( CS_TIP_DOC                     CHAR(2) NOT NULL,
             CS_NRO_DOC                     DECIMAL(11, 0) NOT NULL,
             CS_NRO_CAJA                    DECIMAL(3, 0) NOT NULL,
             CS_TIP_CUENTA                  DECIMAL(1, 0) NOT NULL,
             CS_NRO_CUENTA                  DECIMAL(5, 0) NOT NULL,
             CS_TIP_DOC_AUT                 CHAR(2) NOT NULL,
             CS_NRO_DOC_AUT                 DECIMAL(11, 0) NOT NULL,
             CS_POR_BONIF_COMI              DECIMAL(3, 0) NOT NULL,
             CS_FEC_ALTA                    DATE NOT NULL
           ) END-EXEC.
      ******************************************************************
      * COBOL DECLARATION FOR TABLE ALU0054.CSALTER                    *
      ******************************************************************
       01  CS-ALTER-REG.
      *    *************************************************************
      *                       CS_TIP_DOC
           10 AL-CS-TIP-DOC        PIC X(2).
      *    *************************************************************
      *                       CS_NRO_DOC
           10 AL-CS-NRO-DOC        PIC S9(11)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_NRO_CAJA
           10 AL-CS-NRO-CAJA       PIC S9(3)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_TIP_CUENTA
           10 AL-CS-TIP-CUENTA     PIC S9(1)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_NRO_CUENTA
           10 AL-CS-NRO-CUENTA     PIC S9(5)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_TIP_DOC_AUT
           10 AL-CS-TIP-DOC-AUT    PIC X(2).
      *    *************************************************************
      *                       CS_NRO_DOC_AUT
           10 AL-CS-NRO-DOC-AUT    PIC S9(11)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_POR_BONIF_COMI
           10 AL-CS-POR-BONIF-COMI
              PIC S9(3)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_FEC_ALTA
           10 AL-CS-FEC-ALTA       PIC X(10).
      ******************************************************************
      * THE NUMBER OF COLUMNS DESCRIBED BY THIS DECLARATION IS 9       *
      ******************************************************************
