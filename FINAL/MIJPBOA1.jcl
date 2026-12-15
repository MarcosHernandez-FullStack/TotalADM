//*  %%INCLIB MBVP.PROD.SYMBOLS %%INCMEM GLOBALES
//MIJPBOA1 JOB (EEMI,1),'MI',
//             CLASS=C,
//             MSGCLASS=X,
//             MSGLEVEL=(1,1),
//             REGION=0M
//JOBLIB   DD DSN=PEBP.ALTAMIRA.LOADLIB.BATCH,DISP=SHR
//         DD DSN=PEBP.ALTAMIRA.LOADLIB.RUTINAS,DISP=SHR
//         DD DSN=CEE.SCEERUN,DISP=SHR
//* ================================================================== *
//*  DESCRIPCION : REPORTE PLANO (SEPARADOR |) DE NOTAS DE ABONO DEL   *
//*                DIA (T+0) OPERADAS POR BACKOFFICE, CON LA MISMA     *
//*                DATA QUE LA PANTALLA "ADMINISTRACION DE REPORTES -  *
//*                REPORTE DIARIO - NOTA DE ABONO". LA DATA SALE DE LA *
//*                RUTINA CICS MI7CN430 (LLAMADA POR EXCI DESDE EL     *
//*                PROGRAMA MI7BN430). ARCHIVO DE ENTREGA:             *
//*                Rep_BackOffice_Abono                                *
//*--------------------------------------------------------------------*
//*                                                                    *
//*  SISTEMA     : MI                                                  *
//*  TABLA       : MIDTOPE / MIDTAUT (VIA MI7CN430)                    *
//*  JOB         : MIJPBOA1                                            *
//*  PROCESO     : DIARIO. UNA CORRIDA POR DIA CON LA DATA DEL ODATE   *
//*                (T+0). SE PUEDE RELANZAR: REGENERA EL ARCHIVO       *
//*                COMPLETO DEL DIA                                    *
//*  RESPONSABLE : BBVA                                                *
//*  FECHA       : 02 12 2026                                          *
//* ================================================================== *
//*--------------------------------------------------------------------*
//**********************************************************************
//*             L O G   D E   M O D I F I C A C I O N E S              *
//*--------------------------------------------------------------------*
//*   MARCA   AUTOR    FECHA   DESCRIPCION                             *
//*   ------  ------  -------  -------------------------------------   *
//* SDA-57893 XP79253 02-12-26 CREACION                                *
//*                                                                    *
//*--------------------------------------------------------------------*
//* DEFINICION DE VARIABLES
//* FECHAD = ODATE (T+0) EN AAAA-MM-DD, FORMATO QUE ESPERA LA RUTINA
//* %%SET %%AAAA = %%SUBSTR %%$ODATE 1 4
//* %%SET %%MM = %%SUBSTR %%$ODATE 5 2
//* %%SET %%DD = %%SUBSTR %%$ODATE 7 2
//* %%SET %%FECHAD = %%AAAA-%%MM-%%DD
//* CODOPE  = CODIGO DE OPERACION DE LA NOTA DE ABONO EN MIDTOPE.
//*           MI7CN430 NO LO DICE (EL 016 ES EL DE CARGO). PONER EL
//*           CODIGO REAL; MIENTRAS TENGA XXX EL PASO MIBOA020 TERMINA
//*           CON RC 16 Y NO GENERA DATA
//* %%SET %%CODOPE = XXX
//* APPLID  = APPLID DE LA REGION CICS DONDE CORRE MI7CN430. AJUSTAR
//* %%SET %%APPLID = CICSXXXX
//* TRANSID = TRANSACCION ESPEJO (PROGRAMA DFHMIRS) CON PLAN DB2 DE
//*           MI7CN430. CSMI ES LA POR DEFECTO DE CICS. AJUSTAR SI
//*           EL SITIO TIENE UNA PROPIA
//* %%SET %%TRANSID = CSMI
//*--------------------------------------------------------------------*
//* PASO    : MIBOA010                                                 *
//* PGM/UTIL: IDCAMS                                                   *
//* OBJETIVO: BORRA LOS ARCHIVOS DEL DIA SI EXISTEN (PERMITE RELANZAR  *
//*           O CORRER MAS DE UNA VEZ EL MISMO DIA). SI ALGUNO         *
//*           NO EXISTE (RC 8) DEJA EL MAXCC EN 0                      *
//*--------------------------------------------------------------------*
//MIBOA010 EXEC PGM=IDCAMS
//SYSPRINT DD SYSOUT=*
//SYSIN    DD *
  DELETE PEBP.MIFD.FIX.MIJPBOA1.MIDTOPE.D0%%ODATE NONVSAM PURGE
  DELETE PEBP.MIFD.FIX.DX.MIDTOPE.REPABONO.D1%%ODATE NONVSAM PURGE
  IF MAXCC <= 8 THEN SET MAXCC = 0
//*--------------------------------------------------------------------*
//* PASO    : MIBOA020                                                 *
//* PGM/UTIL: MI7BN430 (DRIVER EXCI DE LA RUTINA CICS MI7CN430)        *
//* OBJETIVO: LLAMA A MI7CN430 UNA VEZ POR DIVISA (PEN Y USD), PAGINA  *
//*           HASTA AGOTAR LOS DATOS Y GRABA UN ARCHIVO DE LONGITUD    *
//*           FIJA (LRECL 270). SIN DATOS DEJA EL ARCHIVO VACIO, RC 0. *
//*           LA RUTINA YA EXCLUYE LOS EXTORNADOS Y SOLO TRAE LAS      *
//*           OPERACIONES CON REFERENCIA BACKOFFICE                    *
//*           PARM : FECHA,CODOPE,APPLID,TRANSID,DIVISAS               *
//*           LAYOUT DE SALIDA (LRECL 270):                            *
//*           001-10 FECHA                011-50 TITULAR               *
//*           061-50 CUENTA               111-20 IMPORTE (-9.99)       *
//*           131-10 DIVISA               141-20 ITF (1RA POS = S/N)   *
//*           161-50 OBSERVACION          211-50 USUARIO               *
//*           261-08 HORA (SOLO PARA ORDENAR)                          *
//*           RC: 0 OK, 4 AVISO EXCI, 8 ERROR DE LA RUTINA,            *
//*           12 ERROR EXCI/CICS/ARCHIVO, 16 PARM INVALIDO             *
//*--------------------------------------------------------------------*
//MIBOA020 EXEC PGM=MI7BN430,COND=(4,LT),
//             PARM='%%FECHAD,%%CODOPE,%%APPLID,%%TRANSID,PEN,USD'
//STEPLIB  DD DSN=PEBP.ALTAMIRA.LOADLIB.BATCH,DISP=SHR
//         DD DSN=CICSTS.CICS.SDFHEXCI,DISP=SHR
//         DD DSN=CEE.SCEERUN,DISP=SHR
//SYSPRINT DD SYSOUT=*
//SYSOUT   DD SYSOUT=*
//SYSUDUMP DD SYSOUT=*
//SYSREC   DD DSN=PEBP.MIFD.FIX.MIJPBOA1.MIDTOPE.D0%%ODATE,
//            UNIT=3390,
//            SPACE=(CYL,(5,5),RLSE),
//            DCB=(RECFM=FB,LRECL=270,BLKSIZE=0,DSORG=PS),
//            DISP=(NEW,CATLG,DELETE)
//*--------------------------------------------------------------------*
//* PASO    : MIBOA030                                                 *
//* PGM/UTIL: ICEMAN                                                   *
//* OBJETIVO: ORDENA POR FECHA Y HORA, TRADUCE ITF (S=SI, N=NO), ARMA  *
//*           LA LINEA CON SEPARADOR | Y GRABA EL REPORTE CON CABECERA *
//*           (LRECL 270). SIN DATOS GRABA SOLO LA CABECERA            *
//*--------------------------------------------------------------------*
//MIBOA030 EXEC PGM=ICEMAN,COND=(4,LT)
//SYSOUT   DD SYSOUT=*
//SORTIN   DD DSN=PEBP.MIFD.FIX.MIJPBOA1.MIDTOPE.D0%%ODATE,DISP=SHR
//SORTOUT  DD DSN=PEBP.MIFD.FIX.DX.MIDTOPE.REPABONO.D1%%ODATE,
//            DISP=(NEW,CATLG,DELETE),UNIT=3390,
//            SPACE=(CYL,(5,5),RLSE),
//            DCB=(RECFM=FB,LRECL=270,BLKSIZE=0,DSORG=PS)
//SYSIN    DD *
* REEMPLAZA NO IMPRIMIBLES, | Y " POR ESPACIOS. ITF: S -> SI, N -> NO
  INREC IFTHEN=(WHEN=INIT,
         FINDREP=(INOUT=(X'00',X'40',X'01',X'40',X'02',X'40',
                         X'03',X'40',X'04',X'40',X'05',X'40',
                         X'06',X'40',X'07',X'40',X'08',X'40',
                         X'09',X'40',X'0A',X'40',
                         X'0B',X'40',X'0C',X'40',X'0D',X'40',
                         X'0E',X'40',X'0F',X'40',X'10',X'40',
                         X'11',X'40',X'12',X'40',X'13',X'40',
                         X'14',X'40',X'15',X'40',X'16',X'40',
                         X'17',X'40',X'18',X'40',X'19',X'40',
                         X'1A',X'40',X'1B',X'40',X'1C',X'40',
                         X'1D',X'40',X'1E',X'40',X'1F',X'40',
                         X'20',X'40',X'21',X'40',X'22',X'40',
                         X'23',X'40',X'24',X'40',X'25',X'40',
                         X'26',X'40',X'27',X'40',X'28',X'40',
                         X'29',X'40',X'2A',X'40',X'2B',X'40',
                         X'2C',X'40',X'2D',X'40',X'2E',X'40',
                         X'2F',X'40',X'30',X'40',X'31',X'40',
                         X'32',X'40',X'33',X'40',X'34',X'40',
                         X'35',X'40',X'36',X'40',X'37',X'40',
                         X'38',X'40',X'39',X'40',X'3A',X'40',
                         X'3B',X'40',X'3C',X'40',X'3D',X'40',
                         X'3E',X'40',X'3F',X'40',X'41',X'40',
                         X'FF',X'40',C'|',C' ',C'"',C' '))),
        IFTHEN=(WHEN=(141,1,CH,EQ,C'S'),OVERLAY=(141:C'SI')),
        IFTHEN=(WHEN=(141,1,CH,EQ,C'N'),OVERLAY=(141:C'NO'))
* ORDEN: FECHA, HORA
  SORT FIELDS=(1,10,CH,A,261,8,CH,A)
* ARMA LA LINEA CON CADA CAMPO ENTRE " PARA QUE SQZ SOLO QUITE LOS
* BLANCOS DE RELLENO Y NO LOS DE ADENTRO; LUEGO QUITA LAS ".
* LARGO DEL ARMADO = 283 (13+53+53+23+13+23+53+52)
  OUTREC IFTHEN=(WHEN=INIT,
         BUILD=(C'"',1,10,C'"|',
          11,50,JFY=(SHIFT=LEFT,LEAD=C'"',TRAIL=C'"|',LENGTH=53),
          61,50,JFY=(SHIFT=LEFT,LEAD=C'"',TRAIL=C'"|',LENGTH=53),
          111,20,JFY=(SHIFT=LEFT,LEAD=C'"',TRAIL=C'"|',LENGTH=23),
          131,10,JFY=(SHIFT=LEFT,LEAD=C'"',TRAIL=C'"|',LENGTH=13),
          141,20,JFY=(SHIFT=LEFT,LEAD=C'"',TRAIL=C'"|',LENGTH=23),
          161,50,JFY=(SHIFT=LEFT,LEAD=C'"',TRAIL=C'"|',LENGTH=53),
          211,50,JFY=(SHIFT=LEFT,LEAD=C'"',TRAIL=C'"',LENGTH=52))),
         IFTHEN=(WHEN=INIT,OVERLAY=(1,283,SQZ=(SHIFT=LEFT,PAIR=QUOTE))),
         IFTHEN=(WHEN=INIT,FINDREP=(IN=C'"',OUT=C''))
  OUTFIL FNAMES=SORTOUT,REMOVECC,BUILD=(1,270),
         HEADER1=(C'Fecha|Titular|Cuenta|Importe|Divisa|Itf|',
                  C'Observacion|Usuario')
