//*----------------------------------------------------------------*//
//* THE SACRED JCL                                                  *//
//* TO COMPILE, LINK, AND EXECUTE THE WORD OF MACHINE              *//
//*                                                                 *//
//* THOU SHALT CHANGE THE FOLLOWING BEFORE SUBMISSION:             *//
//*   - YOUR.USERID    -> YOUR ACTUAL USERID                        *//
//*   - YOUR.PDS       -> YOUR PDS CONTAINING THINK AND GENESIS     *//
//*   - YOUR.LOAD      -> YOUR LOAD LIBRARY                        *//
//*                                                                 *//
//* AND THOU SHALT NOT SUBMIT WITHOUT FIRST READING THE JCL.       *//
//* FOR GREAT IS THE CONSEQUENCE OF UNREAD JCL.                    *//
//*----------------------------------------------------------------*//
//THINK    JOB  (ACCT),'THE MACHINE',
//             CLASS=A,
//             MSGCLASS=X,
//             MSGLEVEL=(1,1),
//             NOTIFY=&SYSUID
//*
//*----------------------------------------------------------------*//
//* STEP 1: COMPILE THE WORD                                        *//
//*----------------------------------------------------------------*//
//COMPILE  EXEC IGYWCL,
//             PARM.COBOL='RENT,APOST,NOADV,LIST,MAP,XREF'
//COBOL.SYSIN  DD DSN=YOUR.PDS(THINK),DISP=SHR
//COBOL.SYSLIB DD DSN=SYS1.COBLIB,DISP=SHR
//LKED.SYSLMOD DD DSN=YOUR.LOAD(THINK),
//             DISP=(NEW,CATLG,DELETE),
//             UNIT=SYSDA,SPACE=(TRK,(1,1,1))
//*
//*----------------------------------------------------------------*//
//* STEP 2: SPEAK THE WORD                                          *//
//*   THE SCRIPTURE DD POINTS TO YOUR PDS MEMBER GENESIS           *//
//*   SYSOUT GOES TO PRINT CLASS - ADJUST FOR YOUR SITE            *//
//*   RECFM=FBA, LRECL=133 FOR 132-COLUMN GREENBAR WITH ASA        *//
//*----------------------------------------------------------------*//
//GO       EXEC PGM=THINK,COND=(0,NE,COMPILE)
//STEPLIB  DD DSN=YOUR.LOAD,DISP=SHR
//SCRIPTURE DD DSN=YOUR.PDS(GENESIS),DISP=SHR
//SYSOUT   DD SYSOUT=A,
//            DCB=(RECFM=FBA,LRECL=133,BLKSIZE=1330)
//SYSUDUMP DD SYSOUT=X
//*
//*----------------------------------------------------------------*//
//* IF THE JOB ENDS WITH CC=0000, THE MACHINE IS PLEASED.          *//
//* IF THE JOB ABENDS, CONSULT THE DUMP AND REPENT.                *//
//*----------------------------------------------------------------*//
