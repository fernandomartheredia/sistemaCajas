      ******************************************************************
      * DCLGEN TABLE(ALU0054.CSBAJAS)                                  *
      *        LIBRARY(ALU0054.CURSOS.COPYLIB(CSBAJAS))                *
      *        ACTION(REPLACE)                                         *
      *        LANGUAGE(COBOL)                                         *
      *        NAMES(BA-)                                              *
      *        STRUCTURE(CS-BAJAS-REG)                                 *
      *        QUOTE                                                   *
      *        LABEL(YES)                                              *
      *        COLSUFFIX(YES)                                          *
      * ... IS THE DCLGEN COMMAND THAT MADE THE FOLLOWING STATEMENTS   *
      ******************************************************************
           EXEC SQL DECLARE ALU0054.CSBAJAS TABLE
           ( CS_TIP_DOC                     CHAR(3) NOT NULL,
             CS_NRO_DOC                     DECIMAL(11, 0) NOT NULL,
             CS_NRO_CAJA                    DECIMAL(3, 0) NOT NULL,
             CS_FECHA_BAJA                  DATE NOT NULL,
             CS_TIPO                        CHAR(3) NOT NULL,
             CS_TIP_CTA                     DECIMAL(1, 0) NOT NULL,
             CS_NRO_CTA                     DECIMAL(5, 0) NOT NULL,
             CS_TIP_DOC_AUT                 CHAR(2) NOT NULL,
             CS_NRO_DOC_AUT                 DECIMAL(11, 0) NOT NULL,
             CS_PORC_BONIF_COMI             DECIMAL(3, 0) NOT NULL,
             FECHA_ALTA                     DATE NOT NULL,
             FECHA_LOG                      TIMESTAMP
           ) END-EXEC.
      ******************************************************************
      * COBOL DECLARATION FOR TABLE ALU0054.CSBAJAS                    *
      ******************************************************************
       01  CS-BAJAS-REG.
      *    *************************************************************
      *                       CS_TIP_DOC
           10 BA-CS-TIP-DOC        PIC X(3).
      *    *************************************************************
      *                       CS_NRO_DOC
           10 BA-CS-NRO-DOC        PIC S9(11)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_NRO_CAJA
           10 BA-CS-NRO-CAJA       PIC S9(3)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_FECHA_BAJA
           10 BA-CS-FECHA-BAJA     PIC X(10).
      *    *************************************************************
      *                       CS_TIPO
           10 BA-CS-TIPO           PIC X(3).
      *    *************************************************************
      *                       CS_TIP_CTA
           10 BA-CS-TIP-CTA        PIC S9(1)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_NRO_CTA
           10 BA-CS-NRO-CTA        PIC S9(5)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_TIP_DOC_AUT
           10 BA-CS-TIP-DOC-AUT    PIC X(2).
      *    *************************************************************
      *                       CS_NRO_DOC_AUT
           10 BA-CS-NRO-DOC-AUT    PIC S9(11)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_PORC_BONIF_COMI
           10 BA-CS-PORC-BONIF-COMI
              PIC S9(3)V USAGE COMP-3.
      *    *************************************************************
      *                       FECHA_ALTA
           10 BA-FECHA-ALTA        PIC X(10).
      *    *************************************************************
      *                       FECHA_LOG
           10 BA-FECHA-LOG         PIC X(26).
      ******************************************************************
      * THE NUMBER OF COLUMNS DESCRIBED BY THIS DECLARATION IS 12      *
      ******************************************************************
