CBL CICS('EXCI')
      * ============================================================== *
      * NOMBRE PROGRAMA : MI7BN430                                     *
      * DESCRIPCION     : DRIVER BATCH (EXCI) DE LA RUTINA CICS        *
      *                   MI7CN430 (REPORTE DIARIO NOTA DE ABONOS Y    *
      *                   CARGOS BACKOFFICE). LLAMA A LA RUTINA CON    *
      *                   EXEC CICS LINK (EXCI), PAGINA HASTA AGOTAR   *
      *                   LOS DATOS Y GRABA UN ARCHIVO PLANO DE        *
      *                   LONGITUD FIJA (LRECL 270). EL JOB FORMATEA   *
      *                   ESE ARCHIVO CON ICEMAN (SEPARADOR | Y        *
      *                   CABECERA). ESTE PROGRAMA NO ACCEDE A DB2.    *
      * COPY            : MIWC0430 (COMMAREA DE MI7CN430)              *
      * -------------------------------------------------------------- *
      * PARM            : 'FECHA,CODOPE,APPLID,TRANSID,DIV1,DIV2,...'  *
      *                   FECHA   AAAA-MM-DD (FORMATO DE FECHA DB2)    *
      *                   CODOPE  CODIGO DE OPERACION, 3 DIGITOS       *
      *                   APPLID  APPLID DE LA REGION CICS             *
      *                   TRANSID TRANSACCION ESPEJO (DFHMIRS), CSMI   *
      *                           SI VIENE VACIA                       *
      *                   DIVn    DIVISAS A EXTRAER, MAXIMO 4          *
      * -------------------------------------------------------------- *
      * DD SYSREC       : SALIDA FB LRECL 270                          *
      *   001-010 FECHA (N430-FECHA-CONT)  011-060 TITULAR             *
      *   061-110 CUENTA                   111-130 IMPORTE (-9.99)     *
      *   131-140 DIVISA                   141-160 ITF (1RA POS = S/N) *
      *   161-210 OBSERVACION (39 POS.)    211-260 USUARIO             *
      *   261-268 HORA (SOLO PARA ORDENAR) 269-270 LIBRE               *
      * -------------------------------------------------------------- *
      * CODIGOS DE RETORNO                                             *
      *    0  OK (CON O SIN DATOS)                                     *
      *    4  EXCI AVISO (RESP=4), LOS DATOS SON VALIDOS               *
      *    8  LA RUTINA DEVOLVIO ERROR (N430-COD-RETORNO <> 00 Y 10)   *
      *   12  ERROR EXCI/CICS EN EL LINK O ERROR DE ARCHIVO            *
      *   16  PARM INVALIDO                                            *
      * -------------------------------------------------------------- *
      * COMPILACION     : TRADUCTOR CICS CON OPCION EXCI, LINK-EDIT    *
      *                   CON EL STUB DFHXCSTB (SDFHEXCI), AMODE(31)   *
      * -------------------------------------------------------------- *
      * PETICION  ITEM FECHA    AUTOR     DESCRIPCION                  *
      * --------- ---- -------- ------- ------------------------------ *
      * SDA-57893 @000 02122026 XP79253 CREACION                       *
      * ============================================================== *
       IDENTIFICATION DIVISION.
       PROGRAM-ID.   MI7BN430.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SYSREC ASSIGN TO SYSREC
                  FILE STATUS IS WS-FS-SYSREC.
       DATA DIVISION.
       FILE SECTION.
       FD  SYSREC
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS.
       01  REG-SYSREC                       PIC X(270).
      *
       WORKING-STORAGE SECTION.
      *------------------------*
       01 VARIABLES.
          05 WS-FS-SYSREC                  PIC X(02) VALUE SPACES.
          05 WS-FECHA                      PIC X(10) VALUE SPACES.
          05 WS-CODOPE                     PIC X(03) VALUE SPACES.
          05 WS-APPLID                     PIC X(08) VALUE SPACES.
          05 WS-TRANSID                    PIC X(04) VALUE SPACES.
          05 WS-DIVISAS.
             10 WS-DIVISA                  PIC X(03) OCCURS 4 TIMES.
          05 WS-CAMPOS                     PIC 9(02) VALUE ZEROS.
          05 WS-NUM-DIV                    PIC 9(01) VALUE ZEROS.
          05 WS-IDX                        PIC 9(01) VALUE ZEROS.
          05 WS-I                          PIC 9(03) VALUE ZEROS.
          05 WS-PAGINAS                    PIC 9(04) VALUE ZEROS.
          05 WS-REG-DIV                    PIC 9(07) VALUE ZEROS.
          05 WS-REG-TOT                    PIC 9(07) VALUE ZEROS.
          05 WS-PAGINAR                    PIC X(01) VALUE 'N'.
          05 WS-CLAVE-SGTE                 PIC X(26) VALUE SPACES.
          05 WS-LEN-COMMAREA               PIC S9(04) COMP VALUE ZEROS.
          05 WS-RESP-ED                    PIC -(8)9.
          05 WS-RESP2-ED                   PIC -(8)9.
      *
       01 CONSTANTES.
          05 WSC-MI7CN430                  PIC X(08) VALUE 'MI7CN430'.
          05 WSC-USUARIO                   PIC X(07) VALUE 'MIBATCH'.
          05 WSC-CSMI                      PIC X(04) VALUE 'CSMI'.
          05 WSC-CR00                      PIC X(02) VALUE '00'.
          05 WSC-CR10                      PIC X(02) VALUE '10'.
          05 WSC-S                         PIC X(01) VALUE 'S'.
          05 WSC-N                         PIC X(01) VALUE 'N'.
      *   LA RUTINA LEE HASTA WS-I > 24, ES DECIR 25 FILAS POR LLAMADA
      *   (VALIDAR CONTRA EL OCCURS DE MIWC0430)
          05 WSC-MAX-FILAS                 PIC 9(03) VALUE 25.
          05 WSC-MAX-PAGINAS               PIC 9(04) VALUE 1000.
      *
       01 SWITCHES.
          05 SW-SEGUIR                     PIC X(01) VALUE 'S'.
             88 SEGUIR                               VALUE 'S'.
             88 NO-SEGUIR                            VALUE 'N'.
          05 SW-FILA                       PIC X(01) VALUE 'S'.
             88 HAY-FILA                             VALUE 'S'.
             88 SIN-FILA                             VALUE 'N'.
          05 SW-ERROR                      PIC X(01) VALUE 'N'.
             88 HAY-ERROR                            VALUE 'S'.
          05 SW-ARCHIVO                    PIC X(01) VALUE 'N'.
             88 ARCHIVO-ABIERTO                      VALUE 'S'.
      *
      *    RETCODE DEL EXEC CICS LINK EXCI: 5 PALABRAS DE 4 BYTES
       01 WS-RETCODE.
          05 RC-RESP                       PIC S9(08) COMP.
          05 RC-RESP2                      PIC S9(08) COMP.
          05 RC-ABCODE                     PIC X(04).
          05 RC-MSGLEN                     PIC S9(08) COMP.
          05 RC-MSGPTR                     POINTER.
      *
      *    COMMAREA DE LA RUTINA MI7CN430
       01 WS-COMMAREA.
          COPY MIWC0430.
      *
      *    REGISTRO DE SALIDA (LRECL 270)
       01 WS-REG-SAL.
          05 SAL-FECHA                     PIC X(10).
          05 SAL-TITULAR                   PIC X(50).
          05 SAL-CUENTA                    PIC X(50).
          05 SAL-IMPORTE                   PIC -(16)9.99.
          05 SAL-DIVISA                    PIC X(10).
          05 SAL-ITF                       PIC X(20).
          05 SAL-OBSERVACION               PIC X(50).
          05 SAL-USUARIO                   PIC X(50).
          05 SAL-HORA                      PIC X(08).
          05 FILLER                        PIC X(02).
      *
       LINKAGE SECTION.
       01 LK-PARM.
          05 LK-PARM-LEN                   PIC S9(04) COMP.
          05 LK-PARM-DATA                  PIC X(100).
      *----------------------------------------------------------------*
      *              P R O C E D U R E  D I V I S I O N                *
      *----------------------------------------------------------------*
       PROCEDURE DIVISION USING LK-PARM.
      *-------------------*
           PERFORM 1000-INICIO
           IF NOT HAY-ERROR
              PERFORM 2000-PROCESO
           END-IF
           PERFORM 3000-FINAL
           STOP RUN.
      *
      *--------------*
       1000-INICIO.
      *--------------*
           MOVE ZEROS                      TO RETURN-CODE
           MOVE SPACES                     TO WS-DIVISAS
           IF LK-PARM-LEN NOT > ZEROS
      *       DISPLAY 'MI7BN430 - PARM VACIO'
              PERFORM 9100-ERROR-PARM
           ELSE
              UNSTRING LK-PARM-DATA (1:LK-PARM-LEN)
                       DELIMITED BY ','
                  INTO WS-FECHA WS-CODOPE WS-APPLID WS-TRANSID
                       WS-DIVISA (1) WS-DIVISA (2)
                       WS-DIVISA (3) WS-DIVISA (4)
                  TALLYING IN WS-CAMPOS
              END-UNSTRING
              PERFORM 1100-VALIDAR-PARM
           END-IF
           IF NOT HAY-ERROR
              OPEN OUTPUT SYSREC
              IF WS-FS-SYSREC = '00'
                 SET ARCHIVO-ABIERTO       TO TRUE
              ELSE
      *          DISPLAY 'MI7BN430 - ERROR OPEN SYSREC FS='
      *                  WS-FS-SYSREC
                 PERFORM 9300-ERROR-EXCI
              END-IF
           END-IF.
      *
      *--------------------*
       1100-VALIDAR-PARM.
      *--------------------*
           IF WS-FECHA (1:4) NOT NUMERIC OR WS-FECHA (5:1) NOT = '-'
              OR WS-FECHA (6:2) NOT NUMERIC
              OR WS-FECHA (8:1) NOT = '-'
              OR WS-FECHA (9:2) NOT NUMERIC
      *       DISPLAY 'MI7BN430 - FECHA INVALIDA (AAAA-MM-DD): '
      *               WS-FECHA
              PERFORM 9100-ERROR-PARM
           END-IF
           IF WS-CODOPE NOT NUMERIC
      *       DISPLAY 'MI7BN430 - CODOPE INVALIDO: ' WS-CODOPE
              PERFORM 9100-ERROR-PARM
           END-IF
           IF WS-APPLID = SPACES
      *       DISPLAY 'MI7BN430 - APPLID CICS NO INFORMADO'
              PERFORM 9100-ERROR-PARM
           END-IF
           IF WS-TRANSID = SPACES
              MOVE WSC-CSMI                TO WS-TRANSID
           END-IF
           PERFORM VARYING WS-IDX FROM 1 BY 1 UNTIL WS-IDX > 4
              IF WS-DIVISA (WS-IDX) NOT = SPACES
                 ADD 1                     TO WS-NUM-DIV
              END-IF
           END-PERFORM
           IF WS-NUM-DIV = ZEROS
      *       DISPLAY 'MI7BN430 - NO SE INFORMO NINGUNA DIVISA'
              PERFORM 9100-ERROR-PARM
           END-IF.
      *
      *--------------------*
       2000-PROCESO.
      *--------------------*
           PERFORM 2100-EXTRAER-DIVISA
                   VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > WS-NUM-DIV OR HAY-ERROR.
      *
      *--------------------*
       2100-EXTRAER-DIVISA.
      *--------------------*
           MOVE ZEROS                      TO WS-PAGINAS WS-REG-DIV
           MOVE WSC-N                      TO WS-PAGINAR
           MOVE SPACES                     TO WS-CLAVE-SGTE
           SET SEGUIR                      TO TRUE
           PERFORM 2200-PROCESAR-PAGINA UNTIL NO-SEGUIR.
      *    DISPLAY 'MI7BN430 - FECHA ' WS-FECHA ' CODOPE ' WS-CODOPE
      *            ' DIVISA ' WS-DIVISA (WS-IDX)
      *            ' PAGINAS ' WS-PAGINAS ' REGISTROS ' WS-REG-DIV.
      *
      *----------------------*
       2200-PROCESAR-PAGINA.
      *----------------------*
           ADD 1                           TO WS-PAGINAS
           IF WS-PAGINAS > WSC-MAX-PAGINAS
      *       DISPLAY 'MI7BN430 - SE SUPERO EL MAXIMO DE PAGINAS'
              PERFORM 9200-ERROR-RUTINA
           ELSE
              PERFORM 2210-ARMAR-ENTRADA
              PERFORM 2220-LLAMAR-RUTINA
              IF NOT HAY-ERROR
                 EVALUATE N430-COD-RETORNO
                     WHEN WSC-CR00
                          PERFORM 2300-GRABAR-PAGINA
                          IF NOT HAY-ERROR
                             PERFORM 2400-EVALUAR-PAGINACION
                          END-IF
                     WHEN WSC-CR10
      *                   SIN DATOS (PRIMERA PAGINA) O FIN DE DATOS
                          SET NO-SEGUIR    TO TRUE
                     WHEN OTHER
      *                   DISPLAY 'MI7BN430 - ERROR EN MI7CN430 RET='
      *                           N430-COD-RETORNO ' '
      *                           N430-COD-ERROR-DEV
      *                   DISPLAY 'MI7BN430 - ' N430-VAR1-ERROR ' '
      *                           N430-VAR2-ERROR
                          PERFORM 9200-ERROR-RUTINA
                 END-EVALUATE
              END-IF
           END-IF.
      *
      *----------------------*
       2210-ARMAR-ENTRADA.
      *----------------------*
           INITIALIZE WS-COMMAREA
           MOVE WSC-USUARIO                TO N430-USUARIO
           MOVE WS-FECHA                   TO N430-FECHA
           MOVE WS-CODOPE                  TO N430-CODOPE
           MOVE WS-DIVISA (WS-IDX)         TO N430-CODDIV
           MOVE WSC-N                      TO N430-IND-SOBREGIRO
           MOVE WS-PAGINAR                 TO N430-IND-PAGINAC
           IF WS-PAGINAR = WSC-S
              MOVE WS-CLAVE-SGTE           TO N430-ENT-CLAVESGTE
           END-IF.
      *
      *----------------------*
       2220-LLAMAR-RUTINA.
      *----------------------*
           MOVE LENGTH OF WS-COMMAREA      TO WS-LEN-COMMAREA
           EXEC CICS LINK PROGRAM    (WSC-MI7CN430)
                          COMMAREA   (WS-COMMAREA)
                          LENGTH     (WS-LEN-COMMAREA)
                          DATALENGTH (WS-LEN-COMMAREA)
                          APPLID     (WS-APPLID)
                          TRANSID    (WS-TRANSID)
                          RETCODE    (WS-RETCODE)
           END-EXEC
           EVALUATE RC-RESP
               WHEN ZEROS
                    CONTINUE
               WHEN 4
      *             EXCI: EL DPL TERMINO, FALLO EL CIERRE DEL PIPE
                    MOVE RC-RESP2          TO WS-RESP2-ED
      *             DISPLAY 'MI7BN430 - AVISO EXCI RESP=4 RESP2='
      *                     WS-RESP2-ED
                    IF RETURN-CODE < 4
                       MOVE 4              TO RETURN-CODE
                    END-IF
               WHEN OTHER
                    MOVE RC-RESP           TO WS-RESP-ED
                    MOVE RC-RESP2          TO WS-RESP2-ED
      *             DISPLAY 'MI7BN430 - ERROR LINK MI7CN430 RESP='
      *                     WS-RESP-ED ' RESP2=' WS-RESP2-ED
      *                     ' ABCODE=' RC-ABCODE
                    PERFORM 9300-ERROR-EXCI
           END-EVALUATE.
      *
      *----------------------*
       2300-GRABAR-PAGINA.
      *----------------------*
           SET HAY-FILA                    TO TRUE
           PERFORM 2310-GRABAR-FILA
                   VARYING WS-I FROM 1 BY 1
                   UNTIL WS-I > WSC-MAX-FILAS OR SIN-FILA.
      *
      *----------------------*
       2310-GRABAR-FILA.
      *----------------------*
           IF N430-CTASAL (WS-I) = SPACES OR LOW-VALUES
              SET SIN-FILA                 TO TRUE
           ELSE
              MOVE SPACES                  TO WS-REG-SAL
              MOVE N430-FECHA-CONT (WS-I)  TO SAL-FECHA
              MOVE N430-TITULAR    (WS-I)  TO SAL-TITULAR
              MOVE N430-CTASAL     (WS-I)  TO SAL-CUENTA
              MOVE N430-IMPSAL     (WS-I)  TO SAL-IMPORTE
              MOVE N430-DIVISA     (WS-I)  TO SAL-DIVISA
              MOVE N430-OBSERVACION (WS-I) (40:1)
                                           TO SAL-ITF
              MOVE N430-OBSERVACION (WS-I) (1:39)
                                           TO SAL-OBSERVACION
              MOVE N430-USUARIO-SAL (WS-I) TO SAL-USUARIO
              MOVE N430-HORA       (WS-I)  TO SAL-HORA
              WRITE REG-SYSREC FROM WS-REG-SAL
              IF WS-FS-SYSREC = '00'
                 ADD 1                     TO WS-REG-DIV WS-REG-TOT
              ELSE
      *          DISPLAY 'MI7BN430 - ERROR WRITE SYSREC FS='
      *                  WS-FS-SYSREC
                 SET SIN-FILA              TO TRUE
                 PERFORM 9300-ERROR-EXCI
              END-IF
           END-IF.
      *
      *--------------------------*
       2400-EVALUAR-PAGINACION.
      *--------------------------*
           IF N430-HAY-MAS = WSC-S
              IF N430-CLAVE-SGTE = WS-CLAVE-SGTE
      *          DISPLAY 'MI7BN430 - LA PAGINACION NO AVANZA, CLAVE='
      *                  N430-CLAVE-SGTE
                 PERFORM 9200-ERROR-RUTINA
              ELSE
                 MOVE N430-CLAVE-SGTE      TO WS-CLAVE-SGTE
                 MOVE WSC-S                TO WS-PAGINAR
              END-IF
           ELSE
              SET NO-SEGUIR                TO TRUE
           END-IF.
      *
      *--------------------*
       9100-ERROR-PARM.
      *--------------------*
           MOVE 16                         TO RETURN-CODE
           SET HAY-ERROR                   TO TRUE
           SET NO-SEGUIR                   TO TRUE.
      *
      *--------------------*
       9200-ERROR-RUTINA.
      *--------------------*
           MOVE 8                          TO RETURN-CODE
           SET HAY-ERROR                   TO TRUE
           SET NO-SEGUIR                   TO TRUE.
      *
      *--------------------*
       9300-ERROR-EXCI.
      *--------------------*
           MOVE 12                         TO RETURN-CODE
           SET HAY-ERROR                   TO TRUE
           SET NO-SEGUIR                   TO TRUE.
      *
      *-----------*
       3000-FINAL.
      *-----------*
           IF ARCHIVO-ABIERTO
              CLOSE SYSREC
           END-IF.
      *    DISPLAY 'MI7BN430 - TOTAL REGISTROS ' WS-REG-TOT
      *            ' RETURN-CODE ' RETURN-CODE.
