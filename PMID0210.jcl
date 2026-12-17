//*  %%INCLIB MBVD.PROD.SYMBOLS %%INCMEM GLOBALES
//PMID0210 JOB (POSG,1),'REP FRANQ',
//             CLASS=J,
//             MSGCLASS=X,
//             MSGLEVEL=(1,1),
//             REGION=0M
//JOBLIB   DD DISP=SHR,DSN=PEBD.ALTAMIRA.LOADLIB.BATCH
//         DD DISP=SHR,DSN=PEBD.ALTAMIRA.LOADLIB.RUTINAS
//         DD DISP=SHR,DSN=CEE.SCEERUN
//         DD DISP=SHR,DSN=LDB2DTDB.SDSNEXIT
//         DD DISP=SHR,DSN=LDB2DTDB.SDSNLOAD
//MYLIB JCLLIB ORDER=MBVD.ALTAMIRA.PROCLIB
//* %%SET %%FECHAS = %%ODATE
//*
//PMID0210 EXEC PMIDPF21,FECHA=%%ODATE
//*
//* ================================================================== *
//* MIDAS LOCAL - MERCADOS GLOBALES                                    *
//* PROCESO     : PMIP0210.                                            *
//* DESCRIPCION : REPORTE CONTROL DE FRANQUICIAS                       *
//* AUTOR       : KALLPA.                                              *
//* FECHA       : MARZO DEL 2017.                                      *
//* ------------------------------------------------------------------ *
//* PETICION    AUTOR     FECHA          DESCRIPCION                   *
//* ----------- -------- -------- ------------------------------------ *
//* 6842017009  KALLPA   13-03-17 CREACION DE JCL                      *
//* ------------------------------------------------------------------ *
//* ------------------------------------------------------------------ *
//* PASO       : MIPF2120                                              *
//* PROGRAMA   : MI3C7192                                              *
//* DESCRIPCION: GENERA REPORTE CONTROL DE FRANQUICIAS                 *
//* ------------------------------------------------------------------ *
//MIPF2120.SYSTSIN  DD *
   DSN SYSTEM(DTDB)
   RUN PROGRAM(MI3C7194) PLAN(PBDMIPB) PARM('%%FECHAS')
   END
