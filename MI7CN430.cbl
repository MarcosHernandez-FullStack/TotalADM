      * ============================================================== *
      * NOMBRE RUTINA  : MI7CN430                                      *
      * DESCRIPCION    : RUTINA PARA INTRANET, REPORTE DE MOV DIARIOS  *
      *                  NOTA DE ABONOS Y CARGOS.                      *
      * COPY           : MIWC0430                                      *
      * -------------------------------------------------------------- *
      * CODIGOS-RETORNO( N430-COD-RETORNO )                            *
      * -----------------------------------                            *
      *  '00'  OK                                                      *
      *  '10'  ELEMENTO NO ENCONTRADO                                  *
      *  '20'  DATOS DE ENTRADA ERRONEOS                               *
      *  '30'  OPCION NO VALIDA                                        *
      *  '98'  REGISTRO DUPLICADO                                      *
      *  '99'  ERROR DB2                                               *
      * -------------------------------------------------------------- *
      * PETICION  ITEM FECHA    AUTOR     DESCRIPCION                  *
      * --------- ---- -------- ------- ------------------------------ *
      * 200808177 @000 19012009 KEMA    GENERACION DE REPORTE DIARIO   *
      * 201004130 @000 13012010 KEMA    AGREGAR CAMPO NRO AUTORIZACION *
      *                25112010 ZAL     SE COMPILO DENUEVO             *
      * ============================================================== *
       IDENTIFICATION DIVISION.
       PROGRAM-ID.   MI7CN430.
       AUTHOR.       KEMA-PERU.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
      *------------------------*
       01 VARIABLES.
          05 W-SQLCODE-EDIT            PIC +ZZZZ VALUE ZEROS.
          05 WS-OPCION                 PIC X(01) VALUE SPACES.
          05 WSC-QG1CABC               PIC X(07) VALUE 'QG1CABC'.
          05 W-CLAVE.
             10 W-ENTIDAD              PIC X(04) VALUE SPACES.
             10 W-CENTRO-ALTA          PIC X(04) VALUE SPACES.
             10 W-FILLER               PIC X(02) VALUE SPACES.
             10 W-CUENTA               PIC X(10) VALUE SPACES.
          05 CON-PEN                   PIC X(03) VALUE 'PEN'.
          05 CON-USD                   PIC X(03) VALUE 'USD'.
          05 WSV-TIMESTAMP             PIC X(26) VALUE
                                           '0001-01-01-00.00.00.000000'.
          05 WS-NOMBRE                 PIC X(60) VALUE SPACES.
          05 WSC-MIE2052               PIC X(07) VALUE 'MIE2052'.
          05 WSC-016                   PIC X(03) VALUE '016'.
          05 WS-ITF                    PIC 9(06)V9(2) VALUE ZEROES.
          05 W-PAPEL-ENTRADA           PIC X(01).
          05 W-COMISION                PIC S9(06)V9(2) VALUE ZEROS.
          05 W-COMISION-ITF            PIC S9(06)V9(2) VALUE ZEROS.
          05 W-COMISION-APLI           PIC S9(06)V9(2) VALUE ZEROS.
          05 W-CARGO-TOT-APLI          PIC S9(06)V9(2) VALUE ZEROS.
          05 WSV-TEMP-SALDO            PIC S9(15)V9(2) VALUE ZEROS.
          05 WSV-NRO-AUTORIZA          PIC 9(08) VALUE ZEROES.
      *
       01 WS-ACUMULADORES.
          05 WS-I                      PIC 9(02)  VALUE 0.
      *
       01 CONSTANTES.
          05 WSC-NUMERICOS.
             10 WSC-N100               PIC 9(01)  VALUE 6.
             10 WSC-N1                 PIC 9(01)  VALUE 1.
          05 CON-00                    PIC X(02)  VALUE '00'.
          05 WSC-A                     PIC X(01)  VALUE 'A'.
          05 WSC-C                     PIC X(01)  VALUE 'C'.
          05 WSC-1                     PIC X(01)  VALUE '1'.
          05 WSC-2                     PIC X(01)  VALUE '2'.
          05 WSC-BD                    PIC X(02)  VALUE 'BD'.
          05 WSC-D                     PIC X(01)  VALUE 'D'.
          05 WSC-G                     PIC X(01)  VALUE 'G'.
          05 WSC-X                     PIC X(20)  VALUE 'X'.
          05 WSC-CLI                   PIC X(03)  VALUE 'CLI'.
          05 WSC-TAR                   PIC X(03)  VALUE 'TAR'.
          05 WSC-PU                    PIC X(03)  VALUE 'PU'.
          05 WSC-RETURN-CODE.
             10 WSC-CR00               PIC X(02)  VALUE '00'.
             10 WSC-CR10               PIC X(02)  VALUE '10'.
             10 WSC-CR20               PIC X(02)  VALUE '20'.
             10 WSC-CR30               PIC X(02)  VALUE '30'.
             10 WSC-CR99               PIC X(02)  VALUE '99'.
          05 WSC-OPCION1               PIC X(01)  VALUE '1'.
          05 WSC-N                     PIC X(01)  VALUE 'N'.
          05 WSC-S                     PIC X(01)  VALUE 'S'.
          05 WSC-0111                  PIC X(04)  VALUE '0111'.
          05 WSC-MI7CN430              PIC X(08)  VALUE 'MI7CN430'.
          05 WSC-QG1CABC               PIC X(07)  VALUE 'QG1CABC'.
          05 WSC-ERROR                 PIC X(20)  VALUE
             'ERROR DB2 :         '.
          05 WSC-SEL-AUT               PIC X(20)  VALUE
             'SELECT : MIDTAUT    '.
          05 WSC-MSJE1                 PIC X(20)  VALUE
             'NO EXISTEN DATOS A  '.
          05 WSC-MSJE2                 PIC X(20)  VALUE
             'LISTAR              '.
          05 WSC-ERROR-CURFE           PIC X(20)  VALUE
             'ERROR OPEN CUR-FECHA'.
          05 WSC-ERROR-CURCAR          PIC X(20)  VALUE
             'ERROR OPEN CUR-CARGO'.
          05 WSC-E-FETCH-CARG          PIC X(20)  VALUE
             'FETCH CUR-CARGO     '.
          05 WSC-CLOSE-CURCAR          PIC X(20)  VALUE
             'CLOSE: CUR-CARGO    '.
          05 WSC-CLOSE-CURFEC          PIC X(20)  VALUE
             'CLOSE: CUR-FECHA    '.
      *
       01 SWITCHES.
          05 WSS-DB2-RETURN-CODE       PIC S9(09) COMP.
             88 WSS-88-DB2-OK                          VALUE +0.
             88 WSS-88-DB2-NOFOUND                     VALUE +100.
          05 SW-FIN-CURSOR             PIC X(01)       VALUE 'N'.
             88 FIN-CURSOR                             VALUE 'S'.
          05 WS-I-DATOS-ENTRADA        PIC X(01)       VALUE 'S'.
             88 DATO-OK                                VALUE 'S'.
             88 DATO-NOK                               VALUE 'N'.
      *    ----------------------------------------------------------- *
      *                     C O P Y S                                  *
      *    ----------------------------------------------------------- *
      *                                   COPY PARA EL PROGRAMA DE ABEND
       01 QGECABC-01.
          COPY QGECABC.
      *                                     INTERFAZ DE TABLAS GENERALES
       01 TCWC0000-01.
          COPY TCWC0000.
      *
      *01 CNWCVIS0-01.
      *   COPY CNWCVIS0.
      *                    COPY PARA ACCEDER A DATOS BASICOS DE PERSONAS
       01 PEWC5000-REG.
          COPY PEWC5000.
      *    ----------------------------------------------------------- *
      *               DCLGEN Y COPY DE LA TABLA                        *
      *    ----------------------------------------------------------- *
           EXEC SQL INCLUDE  SQLCA     END-EXEC.
           EXEC SQL INCLUDE  MIGTOPE   END-EXEC.
      *201004130-INI
           EXEC SQL INCLUDE  MIGTAUT   END-EXEC.
      *201004130-FIN
      *
      *    ----------------------------------------------------------- *
      *                C U R S O R E S                                 *
      *    ----------------------------------------------------------- *
      *
      *    Cursor para reporte diario de abonos y cargos
           EXEC SQL DECLARE CUR-FECHA CURSOR FOR
                    SELECT MOPE_ENTIDAD  ,
                           MOPE_CENTRO   ,
                           MOPE_NROCTA   ,
                           MOPE_NROOPE   ,
                           MOPE_CODOPE   ,
                           MOPE_CODDIV   ,
                           MOPE_AFECTA   ,
                           MOPE_IMPORTE  ,
                           MOPE_OBSERVA  ,
                           MOPE_FECHA    ,
                           MOPE_USER     ,
                           MOPE_TIMESTAMP,
                           MOPE_FECHA_EXT
                    FROM   MIDTOPE
                    WHERE  MOPE_FECHA   = :MOPE-FECHA
                      AND  MOPE_TIMESTAMP >:MOPE-TIMESTAMP
                      AND  MOPE_CODOPE  = :MOPE-CODOPE
                      AND  MOPE_CODDIV  = :MOPE-CODDIV
                      AND  MOPE_EXTORNO <> :MOPE-EXTORNO
                      AND  MOPE_REFERENCIA = 'BACKOFFICE'
                      ORDER BY MOPE_TIMESTAMP ASC
           END-EXEC.
      *    Cursor para reporte diario de cargos sobregirados
           EXEC SQL DECLARE CUR-CARGOS CURSOR FOR
                    SELECT A.MOPE_ENTIDAD  ,
                           A.MOPE_CENTRO   ,
                           A.MOPE_NROCTA   ,
                           A.MOPE_NROOPE   ,
                           A.MOPE_CODOPE   ,
                           A.MOPE_CODDIV   ,
                           A.MOPE_AFECTA   ,
                           A.MOPE_IMPORTE  ,
                           A.MOPE_OBSERVA  ,
                           A.MOPE_FECHA    ,
                           A.MOPE_USER     ,
                           A.MOPE_TIMESTAMP,
                           A.MOPE_FECHA_EXT,
                           B.MAUT_NRO_AUTO
                    FROM   MIDTOPE A, MIDTAUT B
                    WHERE  A.MOPE_FECHA   = :MOPE-FECHA
                      AND  A.MOPE_TIMESTAMP >:MOPE-TIMESTAMP
                      AND  A.MOPE_CODOPE  = :MOPE-CODOPE
                      AND  A.MOPE_CODDIV  = :MOPE-CODDIV
                      AND  A.MOPE_EXTORNO <> :MOPE-EXTORNO
      *201004130-INI
                      AND  A.MOPE_ENTIDAD = B.MAUT_ENTIDAD
                      AND  A.MOPE_CENTRO  = B.MAUT_CENTRO
                      AND  A.MOPE_NROCTA  = B.MAUT_NROCTA
                      AND  A.MOPE_NROOPE  = B.MAUT_NROOPE
      *201004130-FIN
                      ORDER BY MOPE_TIMESTAMP ASC
           END-EXEC.
      *    ----------------------------------------------------------- *
      *                      LINKAGE SECTION                           *
      *    ----------------------------------------------------------- *
       LINKAGE SECTION.
       01  DFHCOMMAREA.
           COPY MIWC0430.
      *----------------------------------------------------------------*
      *              P R O C E D U R E  D I V I S I O N                *
      *----------------------------------------------------------------*
       PROCEDURE DIVISION.
      *-------------------*
           PERFORM 1000-INICIO
           PERFORM 2000-PROCESO
           PERFORM 3000-FINAL.
      *
      *--------------*
       1000-INICIO.
      *--------------*
           INITIALIZE                        N430-SALIDA
           MOVE '00'                      TO N430-COD-RETORNO

           IF N430-USUARIO   EQUAL SPACES OR LOW-VALUES
              MOVE WSC-CR20               TO N430-COD-RETORNO
              MOVE 'INGRESE LA FECHA    ' TO N430-VAR1-ERROR
              MOVE 'N430-FECHA  '         TO N430-VAR2-ERROR
              PERFORM 3000-FINAL
           END-IF.
      *
           IF N430-FECHA     EQUAL ZEROS OR LOW-VALUES
              MOVE WSC-CR20               TO N430-COD-RETORNO
              MOVE 'INGRESE LA FECHA    ' TO N430-VAR1-ERROR
              MOVE 'N430-FECHA  '         TO N430-VAR2-ERROR
              PERFORM 3000-FINAL
           END-IF.
      *
           IF N430-CODOPE    EQUAL ZEROS OR LOW-VALUES
              MOVE WSC-CR20               TO N430-COD-RETORNO
              MOVE 'INGRESE CODIGO OPERA' TO N430-VAR1-ERROR
              MOVE 'N430-CODOPE '         TO N430-VAR2-ERROR
              PERFORM 3000-FINAL
           END-IF.
      *
           IF N430-CODDIV    EQUAL ZEROS OR LOW-VALUES
              MOVE WSC-CR20               TO N430-COD-RETORNO
              MOVE 'INGRESE CODIGO DIVIS' TO N430-VAR1-ERROR
              MOVE 'N430-CODDIV '         TO N430-VAR2-ERROR
              PERFORM 3000-FINAL
           END-IF.
      *
      *--------------------*
       2000-PROCESO.
      *--------------------*
           MOVE N430-FECHA                 TO MOPE-FECHA
           MOVE N430-CODOPE                TO MOPE-CODOPE
           MOVE N430-CODDIV                TO MOPE-CODDIV
           MOVE ZEROS                      TO WSV-TEMP-SALDO
      *
           IF N430-IND-PAGINAC  = WSC-S
              MOVE N430-ENT-CLAVESGTE      TO MOPE-TIMESTAMP
           ELSE
              MOVE WSV-TIMESTAMP           TO MOPE-TIMESTAMP
           END-IF.
      *
           IF N430-IND-SOBREGIRO EQUAL WSC-N
              PERFORM 2100-OPEN-CUR-FECHAS
              PERFORM 2200-LEER-CUR-FECHAS UNTIL FIN-CURSOR OR
                                  DATO-NOK OR WS-I > 24
              IF DATO-OK
                 MOVE WSV-TEMP-SALDO          TO N430-IMPORT-TOTAL
                 PERFORM 2300-CLOSE-CUR-FECHAS
              END-IF
           ELSE
              PERFORM 2100-OPEN-SOBREGIROS
              PERFORM 2200-LEER-SOBREGIROS UNTIL FIN-CURSOR OR
                                  DATO-NOK OR WS-I > 24
              IF DATO-OK
                 MOVE WSV-TEMP-SALDO          TO N430-IMPORT-TOTAL
                 PERFORM 2300-CLOSE-SOBREGIROS
              END-IF
           END-IF
      *
           IF WS-I   = ZEROS
              MOVE WSC-CR10                TO N430-COD-RETORNO
      *201004130-INI
              MOVE WSC-MIE2052             TO N430-COD-ERROR-DEV
              MOVE WSC-MSJE1               TO N430-VAR1-ERROR
              MOVE WSC-MSJE2               TO N430-VAR2-ERROR
      *201004130-FIN
              PERFORM 3000-FINAL
           END-IF.
      *
      *    Valida si hay mas datos para paginar
      *
           IF WS-I  < 25
              MOVE WSC-N                   TO N430-HAY-MAS
              MOVE SPACES                  TO N430-CLAVE-SGTE
           ELSE
              MOVE WSC-S                   TO N430-HAY-MAS
              MOVE MOPE-TIMESTAMP          TO N430-CLAVE-SGTE
           END-IF.
      *
      *----------------------------*
       2100-OPEN-CUR-FECHAS.
      *----------------------------*
           MOVE WSC-S                      TO MOPE-EXTORNO
           EXEC SQL OPEN CUR-FECHA END-EXEC
           EVALUATE SQLCODE
               WHEN 0
                    CONTINUE
               WHEN OTHER
                    MOVE WSC-CR99          TO N430-COD-RETORNO
                    MOVE SQLCODE           TO W-SQLCODE-EDIT
                    MOVE WSC-MIE2052       TO N430-COD-ERROR-DEV
                    MOVE WSC-ERROR-CURFE   TO N430-VAR1-ERROR
                    MOVE W-SQLCODE-EDIT    TO N430-VAR2-ERROR(2:5)
                    PERFORM 3000-FINAL
           END-EVALUATE.
      *
      *----------------------------*
       2100-OPEN-SOBREGIROS.
      *----------------------------*
           MOVE WSC-S                      TO MOPE-EXTORNO
           EXEC SQL OPEN CUR-CARGOS END-EXEC
           EVALUATE SQLCODE
               WHEN 0
                    CONTINUE
               WHEN OTHER
                    MOVE WSC-CR99          TO N430-COD-RETORNO
                    MOVE SQLCODE           TO W-SQLCODE-EDIT
                    MOVE WSC-MIE2052       TO N430-COD-ERROR-DEV
                    MOVE WSC-ERROR-CURCAR  TO N430-VAR1-ERROR
                    MOVE W-SQLCODE-EDIT    TO N430-VAR2-ERROR(2:5)
                    PERFORM 3000-FINAL
           END-EVALUATE.
      *
      *----------------------*
       2200-LEER-CUR-FECHAS.
      *----------------------*
           EXEC SQL
                FETCH CUR-FECHA
                INTO :MOPE-ENTIDAD  ,
                     :MOPE-CENTRO   ,
                     :MOPE-NROCTA   ,
                     :MOPE-NROOPE   ,
                     :MOPE-CODOPE   ,
                     :MOPE-CODDIV   ,
                     :MOPE-AFECTA   ,
                     :MOPE-IMPORTE  ,
                     :MOPE-OBSERVA  ,
                     :MOPE-FECHA    ,
                     :MOPE-USER     ,
                     :MOPE-TIMESTAMP,
                     :MOPE-FECHA-EXT
           END-EXEC
      *
           EVALUATE SQLCODE
               WHEN 0
      *201004130-INI
                    IF N430-CODOPE  = WSC-016
                       PERFORM 2210-SELECT-MIDTAUT
                    END-IF
      *201004130-FIN
                    PERFORM 2110-BUSCAR-PERSONA
                    COMPUTE WSV-TEMP-SALDO  = WSV-TEMP-SALDO  +
                                              MOPE-IMPORTE
                    PERFORM 2400-MUEVE-DATOS
               WHEN +100
                    SET FIN-CURSOR         TO TRUE
               WHEN OTHER
                    MOVE WSC-CR99          TO N430-COD-RETORNO
                    MOVE SQLCODE           TO W-SQLCODE-EDIT
                    MOVE WSC-MIE2052       TO N430-COD-ERROR-DEV
                    MOVE WSC-ERROR         TO N430-VAR1-ERROR
                    MOVE W-SQLCODE-EDIT    TO N430-VAR1-ERROR(16:5)
                    MOVE 'FETCH CUR-FECHA' TO N430-VAR2-ERROR
                    PERFORM 3000-FINAL
           END-EVALUATE.
      *
      *201004130-INI
      *----------------------*
       2200-LEER-SOBREGIROS.
      *----------------------*
           EXEC SQL
                FETCH CUR-CARGOS
                INTO :MOPE-ENTIDAD  ,
                     :MOPE-CENTRO   ,
                     :MOPE-NROCTA   ,
                     :MOPE-NROOPE   ,
                     :MOPE-CODOPE   ,
                     :MOPE-CODDIV   ,
                     :MOPE-AFECTA   ,
                     :MOPE-IMPORTE  ,
                     :MOPE-OBSERVA  ,
                     :MOPE-FECHA    ,
                     :MOPE-USER     ,
                     :MOPE-TIMESTAMP,
                     :MOPE-FECHA-EXT,
                     :MAUT-NRO-AUTO
           END-EXEC
      *
           EVALUATE SQLCODE
               WHEN 0
                    MOVE MAUT-NRO-AUTO     TO WSV-NRO-AUTORIZA
                    PERFORM 2110-BUSCAR-PERSONA
                    COMPUTE WSV-TEMP-SALDO  = WSV-TEMP-SALDO  +
                                              MOPE-IMPORTE
                    PERFORM 2400-MUEVE-DATOS
               WHEN +100
                    SET FIN-CURSOR         TO TRUE
               WHEN OTHER
                    MOVE WSC-CR99          TO N430-COD-RETORNO
                    MOVE SQLCODE           TO W-SQLCODE-EDIT
                    MOVE WSC-MIE2052       TO N430-COD-ERROR-DEV
                    MOVE WSC-ERROR         TO N430-VAR1-ERROR
                    MOVE W-SQLCODE-EDIT    TO N430-VAR1-ERROR(16:5)
                    MOVE WSC-E-FETCH-CARG  TO N430-VAR2-ERROR
                    PERFORM 3000-FINAL
           END-EVALUATE.
      *
      *-----------------*
       2210-SELECT-MIDTAUT.
      *-----------------*
           MOVE MOPE-ENTIDAD               TO MAUT-ENTIDAD
           MOVE MOPE-CENTRO                TO MAUT-CENTRO
           MOVE MOPE-NROCTA                TO MAUT-NROCTA
           MOVE MOPE-NROOPE                TO MAUT-NROOPE

           EXEC SQL
                SELECT MAUT_NRO_AUTO
                 INTO :MAUT-NRO-AUTO
                 FROM  MIDTAUT
              WHERE MAUT_ENTIDAD = :MAUT-ENTIDAD
                AND MAUT_CENTRO  = :MAUT-CENTRO
                AND MAUT_NROCTA  = :MAUT-NROCTA
                AND MAUT_NROOPE  = :MAUT-NROOPE
           END-EXEC

           EVALUATE SQLCODE
           WHEN 0
                MOVE MAUT-NRO-AUTO         TO WSV-NRO-AUTORIZA
           WHEN 100
                IF N430-IND-SOBREGIRO EQUAL WSC-N
                   MOVE ZEROES             TO WSV-NRO-AUTORIZA
                ELSE
                   SET FIN-CURSOR          TO TRUE
                END-IF
           WHEN OTHER
                MOVE WSC-CR99              TO N430-COD-RETORNO
                MOVE SQLCODE               TO W-SQLCODE-EDIT
                MOVE WSC-MIE2052           TO N430-COD-ERROR-DEV
                MOVE WSC-ERROR             TO N430-VAR1-ERROR
                MOVE W-SQLCODE-EDIT        TO N430-VAR1-ERROR (13:5)
                MOVE WSC-SEL-AUT           TO N430-VAR2-ERROR
                PERFORM 3000-FINAL
           END-EVALUATE.
      *201004130-FIN
      *--------------------*
       2110-BUSCAR-PERSONA.
      *--------------------*
           INITIALIZE                         PEWC5000-REG
           MOVE MOPE-ENTIDAD               TO W500-PECENTID
           MOVE MOPE-CENTRO                TO W500-OFIAPE
           MOVE MOPE-NROCTA(1:2)           TO W500-CODISER
           MOVE MOPE-NROCTA(3:8)           TO W500-NUMECTA

           MOVE 'T'                        TO W500-CLAINTER
           MOVE '01'                       TO W500-SECINTER
           MOVE 'U'                        TO W500-PEYSELEC

           EXEC CICS
               LINK PROGRAM ('PE2C5000')
                    COMMAREA (PEWC5000-REG)
           END-EXEC.

           IF EIBRESP EQUAL DFHRESP(NORMAL)
              EVALUATE W500-PECRETOR
                  WHEN WSC-CR00
                      MOVE SPACES          TO WS-NOMBRE
                      IF W500-SUJGRUP(1) = 'F'
      *PERSONA NATURAL
                         STRING W500-PRIAPE(1) DELIMITED BY '  '
                                           ' ' DELIMITED BY SIZE
                                W500-SEGAPE(1) DELIMITED BY '  '
                                           ' ' DELIMITED BY SIZE
                                W500-NOMBRE(1) DELIMITED BY '  '
                                               INTO  WS-NOMBRE
                      ELSE
      *PERSONA JURIDICA
                         STRING W500-NOMBRE(1) DELIMITED BY SIZE
                                W500-PRIAPE(1) DELIMITED BY SIZE
                                W500-SEGAPE(1) DELIMITED BY SIZE
                                               INTO  WS-NOMBRE
                      END-IF
                  WHEN WSC-CR10
                      MOVE 'NO EXISTE EN PERSONAS ' TO WS-NOMBRE
                  WHEN WSC-CR20
                      MOVE 'CTA SIN TITULARES     ' TO WS-NOMBRE
                  WHEN WSC-CR30
                      MOVE 'HAY MAS INTERVINIENTES' TO WS-NOMBRE
                  WHEN OTHER
                      MOVE 'ERROR ACCESO PERSONAS ' TO WS-NOMBRE
              END-EVALUATE
           ELSE
              MOVE WSC-MI7CN430            TO ABC-PROGRAMA
              MOVE 'LINK PE2C5000'         TO ABC-REFERENCIA
              MOVE 'PE2C5000'              TO ABC-OBJETO-ERROR
              MOVE '2210-DATOS-CLIENTE(LINK:PE2C5000)'
                                           TO ABC-SQLERRM
              PERFORM 999999-ERROR-CICS
           END-IF.
      *
      *----------------------------*
       2300-CLOSE-CUR-FECHAS.
      *----------------------------*
           EXEC SQL CLOSE CUR-FECHA END-EXEC
      *
           EVALUATE SQLCODE
               WHEN ZEROES
                    CONTINUE
               WHEN OTHER
                    MOVE WSC-CR99          TO N430-COD-RETORNO
                    MOVE SQLCODE           TO W-SQLCODE-EDIT
                    MOVE WSC-MIE2052       TO N430-COD-ERROR-DEV
                    MOVE WSC-ERROR         TO N430-VAR1-ERROR
                    MOVE W-SQLCODE-EDIT    TO N430-VAR1-ERROR (16:5)
                    MOVE WSC-CLOSE-CURFEC  TO N430-VAR2-ERROR
                    PERFORM 3000-FINAL
           END-EVALUATE.
      *201004130-INI
      *----------------------------*
       2300-CLOSE-SOBREGIROS.
      *----------------------------*
           EXEC SQL CLOSE CUR-CARGOS END-EXEC
      *
           EVALUATE SQLCODE
               WHEN ZEROES
                    CONTINUE
               WHEN OTHER
                    MOVE WSC-CR99          TO N430-COD-RETORNO
                    MOVE SQLCODE           TO W-SQLCODE-EDIT
                    MOVE WSC-MIE2052       TO N430-COD-ERROR-DEV
                    MOVE WSC-ERROR         TO N430-VAR1-ERROR
                    MOVE W-SQLCODE-EDIT    TO N430-VAR1-ERROR (16:5)
                    MOVE WSC-CLOSE-CURCAR  TO N430-VAR2-ERROR
                    PERFORM 3000-FINAL
           END-EVALUATE.
      *201004130-FIN
      *--------------------*
       2120-BUSCAR-PERSONA.
      *--------------------*
           INITIALIZE                         PEWC5000-REG
           MOVE MOPE-ENTIDAD               TO W500-PECENTID
           MOVE MOPE-CENTRO                TO W500-OFIAPE
           MOVE WSC-CR00                   TO W500-CODISER
           MOVE MOPE-NROCTA(3:8)           TO W500-NUMECTA

           EXEC CICS
               LINK PROGRAM ('PE2C5000')
                    COMMAREA (W500-REGISTRO)
           END-EXEC.

           IF EIBRESP NOT EQUAL DFHRESP(NORMAL)
               MOVE 'ERROR CICS PE2C5000'   TO ABC-REFERENCIA
               MOVE 'PE2C5000'              TO ABC-OBJETO-ERROR
               PERFORM 999999-ERROR-CICS
           END-IF.

           EVALUATE W500-PECRETOR
             WHEN WSC-CR00
                 MOVE SPACES           TO WS-NOMBRE
                 IF W500-SUJGRUP(1) = 'F'
      *          PERSONA NATURAL
                    STRING W500-PRIAPE(1) DELIMITED BY '  '
                                      ' ' DELIMITED BY SIZE
                           W500-SEGAPE(1) DELIMITED BY '  '
                                      ' ' DELIMITED BY SIZE
                           W500-NOMBRE(1) DELIMITED BY '  '
                                          INTO WS-NOMBRE
                 ELSE
      *          PERSONA JURIDICA
                    STRING W500-NOMBRE(1) DELIMITED BY SIZE
                           W500-PRIAPE(1) DELIMITED BY SIZE
                              W500-SEGAPE(1) DELIMITED BY SIZE
                                             INTO WS-NOMBRE
                 END-IF
             WHEN WSC-CR10
                 MOVE 'NO EXISTE EN PERSONAS ' TO WS-NOMBRE
             WHEN WSC-CR20
                 MOVE 'CTA SIN TITULARES     ' TO WS-NOMBRE
             WHEN WSC-CR30
                 MOVE 'HAY MAS INTERVINIENTES' TO WS-NOMBRE
             WHEN OTHER
                 MOVE 'ERROR ACCESO PERSONAS ' TO WS-NOMBRE
           END-EVALUATE.
      *
      *-----------------*
       2400-MUEVE-DATOS.
      *-----------------*
           ADD        1                TO WS-I
           MOVE MOPE-ENTIDAD           TO N430-CTASAL     (WS-I)(01:04)
           MOVE '-'                    TO N430-CTASAL     (WS-I)(05:01)
           MOVE MOPE-CENTRO            TO N430-CTASAL     (WS-I)(06:04)
           MOVE '-'                    TO N430-CTASAL     (WS-I)(10:01)
           MOVE WSC-CR00               TO N430-CTASAL     (WS-I)(11:02)
           MOVE '-'                    TO N430-CTASAL     (WS-I)(13:01)
           MOVE MOPE-NROCTA            TO N430-CTASAL     (WS-I)(14:10)
           MOVE MOPE-CODDIV            TO N430-DIVISA     (WS-I)
           MOVE MOPE-IMPORTE           TO N430-IMPSAL     (WS-I)
           MOVE MOPE-OBSERVA           TO N430-OBSERVACION(WS-I)(1:39)
           MOVE MOPE-AFECTA            TO N430-OBSERVACION(WS-I)(40:1)
           MOVE MOPE-USER              TO N430-USUARIO-SAL(WS-I)
           MOVE MOPE-TIMESTAMP(12:8)   TO N430-HORA       (WS-I)
           MOVE ':'                    TO N430-HORA       (WS-I)(3:1)
                                          N430-HORA       (WS-I)(6:1)
           MOVE WS-NOMBRE              TO N430-TITULAR    (WS-I)
           MOVE MOPE-FECHA-EXT         TO N430-FECHA-CONT (WS-I)
      *201004130-INI
           MOVE WSV-NRO-AUTORIZA       TO N430-NRO-AUTO   (WS-I)
      *201004130-FIN
           .
      *
      *-----------------*
       999999-ERROR-CICS.
      *-----------------*
           MOVE 'S'                         TO ABC-ABEND.
           MOVE 'MI7CN430'                  TO ABC-PROGRAMA.
           MOVE EIBFN                       TO ABC-EIBFN.
           MOVE EIBRSRCE                    TO ABC-EIBRSRCE.
           MOVE EIBRCODE                    TO ABC-EIBRCODE.
           MOVE EIBRESP                     TO ABC-EIBRESP1.
           MOVE EIBRESP2                    TO ABC-EIBRESP2.

           EXEC CICS LINK PROGRAM('QG1CABC')
                          COMMAREA(QGECABC)
           END-EXEC.
      *
      *-----------*
       3000-FINAL.
      *-----------*
           EXEC CICS RETURN END-EXEC.
