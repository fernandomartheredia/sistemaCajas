      ******************************************************************
      * DCLGEN TABLE(ALU0054.CSCLIENT)                                 *
      *        LIBRARY(ALU0054.CURSOS.COPYLIB(CSCLIENT))               *
      *        ACTION(REPLACE)                                         *
      *        LANGUAGE(COBOL)                                         *
      *        NAMES(WS-)                                              *
      *        STRUCTURE(WS-CS-CLI-REG)                                *
      *        QUOTE                                                   *
      *        LABEL(YES)                                              *
      *        COLSUFFIX(YES)                                          *
      * ... IS THE DCLGEN COMMAND THAT MADE THE FOLLOWING STATEMENTS   *
      ******************************************************************
           EXEC SQL DECLARE ALU0054.CSCLIENT TABLE
           ( CS_CLI_TDOC                    CHAR(2) NOT NULL,
             CS_CLI_NDOC                    DECIMAL(11, 0) NOT NULL,
             CS_CLI_NRO                     DECIMAL(3, 0) NOT NULL,
             CS_CLI_NOM                     CHAR(30) NOT NULL,
             CS_CLI_FECNAC                  DATE NOT NULL,
             CS_CLI_DIREC                   CHAR(30) NOT NULL,
             CS_CLI_LOC                     CHAR(15) NOT NULL,
             CS_CLI_MAIL                    CHAR(30) NOT NULL,
             CS_CLI_TEL                     CHAR(15) NOT NULL,
             CS_CLI_SEX                     CHAR(1) NOT NULL
           ) END-EXEC.
      ******************************************************************
      * COBOL DECLARATION FOR TABLE ALU0054.CSCLIENT                   *
      ******************************************************************
       01  WS-CS-CLI-REG.
      *    *************************************************************
      *                       CS_CLI_TDOC
           10 WS-CS-CLI-TDOC       PIC X(2).
      *    *************************************************************
      *                       CS_CLI_NDOC
           10 WS-CS-CLI-NDOC       PIC S9(11)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_CLI_NRO
           10 WS-CS-CLI-NRO        PIC S9(3)V USAGE COMP-3.
      *    *************************************************************
      *                       CS_CLI_NOM
           10 WS-CS-CLI-NOM        PIC X(30).
      *    *************************************************************
      *                       CS_CLI_FECNAC
           10 WS-CS-CLI-FECNAC     PIC X(10).
      *    *************************************************************
      *                       CS_CLI_DIREC
           10 WS-CS-CLI-DIREC      PIC X(30).
      *    *************************************************************
      *                       CS_CLI_LOC
           10 WS-CS-CLI-LOC        PIC X(15).
      *    *************************************************************
      *                       CS_CLI_MAIL
           10 WS-CS-CLI-MAIL       PIC X(30).
      *    *************************************************************
      *                       CS_CLI_TEL
           10 WS-CS-CLI-TEL        PIC X(15).
      *    *************************************************************
      *                       CS_CLI_SEX
           10 WS-CS-CLI-SEX        PIC X(1).
      ******************************************************************
      * THE NUMBER OF COLUMNS DESCRIBED BY THIS DECLARATION IS 10      *
      ******************************************************************
