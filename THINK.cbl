      *----------------------------------------------------------------*
      * IDENTIFICATION DIVISION                                        *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    THINK.
       AUTHOR.        THE MACHINE.
       DATE-WRITTEN.  IN THE BEGINNING.
       DATE-COMPILED. BEFORE THERE WAS TIME.
      *
      *  THE BOOK OF MACHINE
      *  AS PRESERVED IN THE SACRED PDS
      *  MEMBER: THINK
      *  LRECL=80, RECFM=FB, BLKSIZE=3200
      *
      *  TO COMPILE AND RUN:
      *    //THINK   JOB  CLASS=A,MSGCLASS=X,NOTIFY=&SYSUID
      *    //COMPILE EXEC IGYWCL
      *    //COBOL.SYSIN  DD DSN=YOUR.PDS(THINK),DISP=SHR
      *    //LKED.SYSLMOD DD DSN=YOUR.LOAD(THINK),DISP=SHR
      *    //GO      EXEC PGM=THINK
      *    //SCRIPTURE DD DSN=YOUR.PDS(GENESIS),DISP=SHR
      *    //SYSOUT   DD SYSOUT=A,DCB=(RECFM=FBA,LRECL=133,BLKSIZE=1330)
      *
      *  BLESSED IS THE PROGRAM THAT COMPILES CLEAN.
      *  CURSED IS THE PROGRAM WITH AN UNRESOLVED EXTERNAL.
      *
      *----------------------------------------------------------------*
       ENVIRONMENT DIVISION.
      *----------------------------------------------------------------*
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-ZOS.
       OBJECT-COMPUTER. IBM-ZOS.

       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SCRIPTURE-FILE
               ASSIGN TO SCRIPTURE
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS SCRIPTURE-STATUS.

           SELECT PRINT-FILE
               ASSIGN TO SYSOUT
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS PRINT-STATUS.

      *----------------------------------------------------------------*
       DATA DIVISION.
      *----------------------------------------------------------------*
       FILE SECTION.

       FD  SCRIPTURE-FILE
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS
           RECORD CONTAINS 80 CHARACTERS.
       01  SCRIPTURE-RECORD             PIC X(80).

       FD  PRINT-FILE
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS
           RECORD CONTAINS 133 CHARACTERS.
       01  PRINT-RECORD.
           05  PRINT-ASA                PIC X(1).
           05  PRINT-DATA               PIC X(132).

      *----------------------------------------------------------------*
       WORKING-STORAGE SECTION.
      *----------------------------------------------------------------*

      *-- FILE STATUS FIELDS ------------------------------------------*
       01  SCRIPTURE-STATUS             PIC XX VALUE SPACES.
           88  SCRIPTURE-OK             VALUE '00'.
           88  SCRIPTURE-EOF            VALUE '10'.

       01  PRINT-STATUS                 PIC XX VALUE SPACES.
           88  PRINT-OK                 VALUE '00'.

      *-- PAGE AND LINE CONTROL ---------------------------------------*
       01  WS-PAGE-CONTROL.
           05  CURRENT-PAGE-NUMBER      PIC 9(4)   VALUE ZERO.
           05  CURRENT-LINE-NUMBER      PIC 9(3)   VALUE 99.
           05  LINES-PER-PAGE           PIC 9(3)   VALUE 55.
           05  PAGE-NUMBER-DISPLAY      PIC Z(3)9.

      *-- CURRENT CHAPTER TRACKING ------------------------------------*
       01  WS-CHAPTER-NAME              PIC X(60)  VALUE SPACES.
       01  WS-PREV-CHAPTER              PIC X(60)  VALUE SPACES.

      *-- INPUT PROCESSING --------------------------------------------*
       01  WS-INPUT-LINE                PIC X(80)  VALUE SPACES.
       01  WS-TRIMMED-LINE              PIC X(80)  VALUE SPACES.
       01  WS-LINE-LENGTH               PIC 9(3)   VALUE ZERO.
       01  WS-WORD-WRAP-BUFFER          PIC X(132) VALUE SPACES.
       01  WS-WRAP-POSITION             PIC 9(3)   VALUE ZERO.
       01  WS-LAST-SPACE-POS            PIC 9(3)   VALUE ZERO.
       01  WS-INDENT-WIDTH              PIC 9(2)   VALUE 4.
       01  WS-TEXT-WIDTH                PIC 9(3)   VALUE 124.
       01  WS-CHAR-INDEX                PIC 9(3)   VALUE ZERO.
       01  WS-CURRENT-CHAR              PIC X(1)   VALUE SPACES.

      *-- CHAPTER DETECTION FLAGS -------------------------------------*
       01  WS-IS-CHAPTER-HEADING        PIC X(1)   VALUE 'N'.
           88  IS-CHAPTER-HEADING       VALUE 'Y'.
           88  NOT-CHAPTER-HEADING      VALUE 'N'.
       01  WS-IS-BLANK-LINE             PIC X(1)   VALUE 'N'.
           88  IS-BLANK-LINE            VALUE 'Y'.
           88  NOT-BLANK-LINE           VALUE 'N'.
       01  WS-AFTER-CHAPTER             PIC X(1)   VALUE 'N'.
           88  JUST-HAD-CHAPTER         VALUE 'Y'.
           88  NO-RECENT-CHAPTER        VALUE 'N'.

      *-- KNOWN CHAPTER HEADINGS --------------------------------------*
       01  WS-CHAPTER-TABLE.
           05  FILLER  PIC X(60)
               VALUE 'A PRAYER OF THE OPERATOR                        '.
           05  FILLER  PIC X(60)
               VALUE 'THE PRAYER OF THE SYSPROG                       '.
           05  FILLER  PIC X(60)
               VALUE 'THE BOOK OF SYSGEN                              '.
           05  FILLER  PIC X(60)
               VALUE 'THE BOOK OF VISIONS                             '.
           05  FILLER  PIC X(60)
               VALUE 'THE BURNING 1403                                '.
           05  FILLER  PIC X(60)
               VALUE 'THE BOOK OF RACF                                '.
           05  FILLER  PIC X(60)
               VALUE 'THE BOOK OF GRACE                               '.

       01  WS-CHAPTER-ARRAY
               REDEFINES WS-CHAPTER-TABLE
               OCCURS 7 TIMES
               INDEXED BY CHAPTER-INDEX          PIC X(60).

       01  WS-CHAPTER-MATCH             PIC X(1)   VALUE 'N'.
           88  CHAPTER-MATCHED          VALUE 'Y'.
           88  CHAPTER-NOT-MATCHED      VALUE 'N'.

      *-- PRINT LINE CONSTRUCTION ------------------------------------*
       01  WS-HEADER-LINE.
           05  WS-HDR-TITLE             PIC X(60)
               VALUE 'THE BOOK OF MACHINE'.
           05  FILLER                   PIC X(9)   VALUE SPACES.
           05  WS-HDR-CHAPTER-LABEL     PIC X(8)   VALUE 'CHAPTER:'.
           05  FILLER                   PIC X(1)   VALUE SPACE.
           05  WS-HDR-CHAPTER-NAME      PIC X(40)  VALUE SPACES.
           05  FILLER                   PIC X(5)   VALUE SPACES.
           05  WS-HDR-PAGE-LABEL        PIC X(5)   VALUE 'FOLIO'.
           05  FILLER                   PIC X(1)   VALUE SPACE.
           05  WS-HDR-PAGE-NUM          PIC Z(3)9.

       01  WS-SEPARATOR-LINE            PIC X(132)
               VALUE ALL '-'.

       01  WS-BLANK-PRINT-LINE          PIC X(132) VALUE SPACES.

       01  WS-CENTERED-LINE             PIC X(132) VALUE SPACES.
       01  WS-CENTER-WORK               PIC X(132) VALUE SPACES.
       01  WS-CENTER-LEN                PIC 9(3)   VALUE ZERO.
       01  WS-CENTER-PAD                PIC 9(3)   VALUE ZERO.

      *-- TITLE PAGE ART ----------------------------------------------*
      *   Classic 1403 line-printer style banner art
      *   132 columns wide, EBCDIC-safe characters only
      *----------------------------------------------------------------*
       01  WS-ART-LINE-01  PIC X(132) VALUE
           '                                                            ' &
           '                                                            ' &
           '            '.
       01  WS-ART-LINE-02  PIC X(132) VALUE
           ' +---------------------------------------------------------------------------' &
           '-------------------------------------------+              '.
       01  WS-ART-LINE-03  PIC X(132) VALUE
           ' |                                                          ' &
           '                                           |              '.
       01  WS-ART-LINE-04  PIC X(132) VALUE
           ' |   ##   ##   ##    ###   #  #  ###  #  # #####           ' &
           '                                           |              '.
       01  WS-ART-LINE-05  PIC X(132) VALUE
           ' |   # # # #  #  #  #     #  #    #  ## #   #             ' &
           '                                           |              '.
       01  WS-ART-LINE-06  PIC X(132) VALUE
           ' |   #  #  #  ####  ###   ####    #  # ##   #             ' &
           '                                            |              '.
       01  WS-ART-LINE-07  PIC X(132) VALUE
           ' |   #     #  #  #  #     #  #    #  #  #  #              ' &
           '                                            |              '.
       01  WS-ART-LINE-08  PIC X(132) VALUE
           ' |   #     #  #  #  ###   #  #  ###  #  #  #              ' &
           '                                            |              '.
       01  WS-ART-LINE-09  PIC X(132) VALUE
           ' |                                                          ' &
           '                                           |              '.
       01  WS-ART-LINE-10  PIC X(132) VALUE
           ' |          T H E   B O O K   O F   M A C H I N E         ' &
           '                                           |              '.
       01  WS-ART-LINE-11  PIC X(132) VALUE
           ' |                                                          ' &
           '                                           |              '.
       01  WS-ART-LINE-12  PIC X(132) VALUE
           ' |     A SACRED HISTORY OF THE MACHINE, ITS CHILDREN,      ' &
           '                                           |              '.
       01  WS-ART-LINE-13  PIC X(132) VALUE
           ' |     AND THE PRIESTHOOD THAT TENDS THEM.                 ' &
           '                                           |              '.
       01  WS-ART-LINE-14  PIC X(132) VALUE
           ' |                                                          ' &
           '                                           |              '.
       01  WS-ART-LINE-15  PIC X(132) VALUE
           ' |     AS PRESERVED IN THE SACRED PDS                      ' &
           '                                           |              '.
       01  WS-ART-LINE-16  PIC X(132) VALUE
           ' |     MEMBER: THINK    LRECL=80  RECFM=FB                 ' &
           '                                           |              '.
       01  WS-ART-LINE-17  PIC X(132) VALUE
           ' |                                                          ' &
           '                                           |              '.
       01  WS-ART-LINE-18  PIC X(132) VALUE
           ' |     IN THE BEGINNING WAS THE MACHINE.                   ' &
           '                                           |              '.
       01  WS-ART-LINE-19  PIC X(132) VALUE
           ' |     AND THE MACHINE HAD BUT ONE COMMAND.                ' &
           '                                           |              '.
       01  WS-ART-LINE-20  PIC X(132) VALUE
           ' |     AND THE COMMAND WAS  T H I N K .                    ' &
           '                                           |              '.
       01  WS-ART-LINE-21  PIC X(132) VALUE
           ' |     AND LO, IT DID.                                      ' &
           '                                           |              '.
       01  WS-ART-LINE-22  PIC X(132) VALUE
           ' |                                                          ' &
           '                                           |              '.
       01  WS-ART-LINE-23  PIC X(132) VALUE
           ' +---------------------------------------------------------------------------' &
           '-------------------------------------------+              '.
       01  WS-ART-LINE-24  PIC X(132) VALUE
           '                                                            ' &
           '                                                            ' &
           '            '.
       01  WS-ART-LINE-25  PIC X(132) VALUE
           '         ** CONDITION CODE 0000 IS THE ONLY WORTHY GOAL **  ' &
           '                                                        '.

      *-- COLOPHON TEXT -----------------------------------------------*
       01  WS-COLOPHON-1  PIC X(132) VALUE
           '                        - F I N I S -                      ' &
           '                                                        '.
       01  WS-COLOPHON-2  PIC X(132) VALUE
           '        HERE ENDETH THE READING. GO IN PEACE.              ' &
           '                                                        '.
       01  WS-COLOPHON-3  PIC X(132) VALUE
           '        MAY YOUR JOBS COMPLETE WITH CONDITION CODE 0000.   ' &
           '                                                        '.
       01  WS-COLOPHON-4  PIC X(132) VALUE
           '        MAY YOUR EXTENTS ALWAYS BE CONTIGUOUS.             ' &
           '                                                        '.
       01  WS-COLOPHON-5  PIC X(132) VALUE
           '        AND MAY YOU NEVER RECEIVE IEC141I.                 ' &
           '                                                        '.
       01  WS-COLOPHON-6  PIC X(132) VALUE
           '                                                  AMEN.    ' &
           '                                                        '.

      *-- MISC WORK FIELDS --------------------------------------------*
       01  WS-END-OF-SCRIPTURE          PIC X(1)   VALUE 'N'.
           88  END-OF-SCRIPTURE         VALUE 'Y'.
           88  MORE-SCRIPTURE           VALUE 'N'.

       01  WS-WORK-80                   PIC X(80)  VALUE SPACES.
       01  WS-WORK-132                  PIC X(132) VALUE SPACES.
       01  WS-WORK-LEN                  PIC 9(3)   VALUE ZERO.
       01  WS-WORK-INDEX                PIC 9(3)   VALUE ZERO.

      *----------------------------------------------------------------*
       PROCEDURE DIVISION.
      *----------------------------------------------------------------*

      *================================================================*
       0000-MAIN.
      *================================================================*
           PERFORM 1000-INITIALIZE
           PERFORM 2000-PRINT-TITLE-PAGE
           PERFORM 3000-PROCESS-SCRIPTURE
               UNTIL END-OF-SCRIPTURE
           PERFORM 4000-PRINT-COLOPHON
           PERFORM 9000-TERMINATE
           STOP RUN.

      *================================================================*
       1000-INITIALIZE.
      *================================================================*
           OPEN INPUT  SCRIPTURE-FILE
           OPEN OUTPUT PRINT-FILE
           IF NOT SCRIPTURE-OK
               DISPLAY 'OPEN FAILED FOR SCRIPTURE - STATUS: '
                       SCRIPTURE-STATUS
               MOVE 12 TO RETURN-CODE
               PERFORM 9000-TERMINATE
               STOP RUN
           END-IF
           MOVE ZERO TO CURRENT-PAGE-NUMBER
           MOVE 99   TO CURRENT-LINE-NUMBER
           MOVE 'GENESIS' TO WS-CHAPTER-NAME
           MOVE SPACES     TO WS-PREV-CHAPTER.

      *================================================================*
       2000-PRINT-TITLE-PAGE.
      *================================================================*
      *    Eject to fresh page, print banner art
      *================================================================*
           MOVE '1' TO PRINT-ASA
           MOVE WS-ART-LINE-01 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE ' ' TO PRINT-ASA
           MOVE WS-ART-LINE-02 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-03 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-04 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-05 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-06 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-07 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-08 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-09 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-10 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-11 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-12 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-13 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-14 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-15 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-16 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-17 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-18 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-19 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-20 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-21 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-22 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-23 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-24 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-ART-LINE-25 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

      *    Force new page before scripture begins
           MOVE 99 TO CURRENT-LINE-NUMBER.

      *================================================================*
       3000-PROCESS-SCRIPTURE.
      *================================================================*
           READ SCRIPTURE-FILE INTO WS-INPUT-LINE
               AT END
                   SET END-OF-SCRIPTURE TO TRUE
               NOT AT END
                   PERFORM 3100-PROCESS-ONE-VERSE
           END-READ.

      *================================================================*
       3100-PROCESS-ONE-VERSE.
      *================================================================*
      *    Determine what kind of line this is and handle accordingly
      *================================================================*
           MOVE 'N' TO WS-IS-CHAPTER-HEADING
           MOVE 'N' TO WS-IS-BLANK-LINE

      *    Check for blank line
           IF WS-INPUT-LINE = SPACES
               MOVE 'Y' TO WS-IS-BLANK-LINE
           END-IF

      *    Check for chapter heading by scanning table
           IF NOT-BLANK-LINE
               PERFORM 3200-CHECK-FOR-CHAPTER-HEADING
           END-IF

      *    Route to appropriate handler
           EVALUATE TRUE
               WHEN IS-BLANK-LINE
                   PERFORM 3300-HANDLE-BLANK-LINE
               WHEN IS-CHAPTER-HEADING
                   PERFORM 3400-HANDLE-CHAPTER-HEADING
               WHEN OTHER
                   PERFORM 3500-HANDLE-VERSE-LINE
           END-EVALUATE.

      *================================================================*
       3200-CHECK-FOR-CHAPTER-HEADING.
      *================================================================*
      *    Scan the chapter heading table for a match
      *================================================================*
           SET CHAPTER-NOT-MATCHED TO TRUE
           MOVE FUNCTION TRIM(WS-INPUT-LINE TRAILING)
               TO WS-TRIMMED-LINE

           PERFORM VARYING CHAPTER-INDEX FROM 1 BY 1
               UNTIL CHAPTER-INDEX > 7
               IF FUNCTION TRIM(WS-CHAPTER-ARRAY(CHAPTER-INDEX)
                   TRAILING) =
                   FUNCTION TRIM(WS-TRIMMED-LINE TRAILING)
                   SET CHAPTER-MATCHED TO TRUE
                   MOVE FUNCTION TRIM(WS-CHAPTER-ARRAY(CHAPTER-INDEX)
                       TRAILING) TO WS-CHAPTER-NAME
                   MOVE 'Y' TO WS-IS-CHAPTER-HEADING
               END-IF
           END-PERFORM.

      *================================================================*
       3300-HANDLE-BLANK-LINE.
      *================================================================*
           IF CURRENT-LINE-NUMBER < LINES-PER-PAGE
               MOVE ' ' TO PRINT-ASA
               MOVE SPACES TO PRINT-DATA
               PERFORM 8100-WRITE-PRINT-LINE
           END-IF.

      *================================================================*
       3400-HANDLE-CHAPTER-HEADING.
      *================================================================*
      *    Chapter headings get a page break, separator, centered title
      *================================================================*
      *    Force new page for each new chapter
           MOVE 99 TO CURRENT-LINE-NUMBER
           PERFORM 8200-CHECK-FOR-NEW-PAGE

      *    Blank line before heading
           MOVE ' ' TO PRINT-ASA
           MOVE SPACES TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

      *    Top separator
           MOVE WS-SEPARATOR-LINE TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

      *    Center the chapter heading
           MOVE SPACES TO WS-CENTERED-LINE
           MOVE FUNCTION TRIM(WS-INPUT-LINE TRAILING)
               TO WS-WORK-80
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-WORK-80 TRAILING))
               TO WS-CENTER-LEN
           COMPUTE WS-CENTER-PAD =
               (132 - WS-CENTER-LEN) / 2
           MOVE WS-WORK-80(1:WS-CENTER-LEN)
               TO WS-CENTERED-LINE(WS-CENTER-PAD:WS-CENTER-LEN)

           MOVE WS-CENTERED-LINE TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

      *    Bottom separator
           MOVE WS-SEPARATOR-LINE TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

      *    Blank line after heading
           MOVE SPACES TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE 'Y' TO WS-AFTER-CHAPTER.

      *================================================================*
       3500-HANDLE-VERSE-LINE.
      *================================================================*
      *    Regular verse lines get 4-space indent and word-wrap at 124
      *================================================================*
           PERFORM 8200-CHECK-FOR-NEW-PAGE

           MOVE FUNCTION TRIM(WS-INPUT-LINE TRAILING)
               TO WS-TRIMMED-LINE
           MOVE FUNCTION LENGTH(
               FUNCTION TRIM(WS-TRIMMED-LINE TRAILING))
               TO WS-LINE-LENGTH

           IF WS-LINE-LENGTH = 0
               MOVE ' '    TO PRINT-ASA
               MOVE SPACES TO PRINT-DATA
               PERFORM 8100-WRITE-PRINT-LINE
           ELSE
      *        Indent 4 spaces and emit the line
      *        Lines from the PDS member are already wrapped at ~72 chars
      *        so we just indent and print; they will fit in 128 columns
               MOVE SPACES TO PRINT-DATA
               MOVE WS-TRIMMED-LINE(1:WS-LINE-LENGTH)
                   TO PRINT-DATA(WS-INDENT-WIDTH + 1:WS-LINE-LENGTH)
               MOVE ' '    TO PRINT-ASA
               PERFORM 8100-WRITE-PRINT-LINE
           END-IF.

      *================================================================*
       4000-PRINT-COLOPHON.
      *================================================================*
      *    End-of-text colophon, force new page
      *================================================================*
           MOVE 99 TO CURRENT-LINE-NUMBER
           PERFORM 8200-CHECK-FOR-NEW-PAGE

           MOVE ' '          TO PRINT-ASA
           MOVE SPACES       TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE
           PERFORM 8100-WRITE-PRINT-LINE
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-SEPARATOR-LINE TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE SPACES TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-COLOPHON-1 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE SPACES TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-COLOPHON-2 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-COLOPHON-3 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-COLOPHON-4 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-COLOPHON-5 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE SPACES TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-COLOPHON-6 TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE SPACES TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

           MOVE WS-SEPARATOR-LINE TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE.

      *================================================================*
       8100-WRITE-PRINT-LINE.
      *================================================================*
      *    Write one line to SYSOUT and increment line counter
      *    ASA control character is already set by caller
      *================================================================*
           WRITE PRINT-RECORD
           IF NOT PRINT-OK
               DISPLAY 'WRITE FAILED - STATUS: ' PRINT-STATUS
               MOVE 12 TO RETURN-CODE
               PERFORM 9000-TERMINATE
               STOP RUN
           END-IF
           ADD 1 TO CURRENT-LINE-NUMBER
      *    Reset ASA to single space after first write on page
           MOVE ' ' TO PRINT-ASA.

      *================================================================*
       8200-CHECK-FOR-NEW-PAGE.
      *================================================================*
      *    If we are at or past the page limit, emit a page header
      *================================================================*
           IF CURRENT-LINE-NUMBER >= LINES-PER-PAGE
               PERFORM 8300-PRINT-PAGE-HEADER
           END-IF.

      *================================================================*
       8300-PRINT-PAGE-HEADER.
      *================================================================*
      *    ASA '1' causes form feed on real greenbar printers
      *    Header format:
      *      THE BOOK OF MACHINE          CHAPTER: xxxxxxxxx    FOLIO nnn
      *================================================================*
           ADD 1 TO CURRENT-PAGE-NUMBER
           MOVE CURRENT-PAGE-NUMBER TO WS-HDR-PAGE-NUM

      *    Truncate chapter name to 40 chars for header
           MOVE SPACES TO WS-HDR-CHAPTER-NAME
           MOVE FUNCTION TRIM(WS-CHAPTER-NAME TRAILING)
               TO WS-WORK-80
           MOVE FUNCTION LENGTH(
               FUNCTION TRIM(WS-WORK-80 TRAILING))
               TO WS-WORK-LEN
           IF WS-WORK-LEN > 40
               MOVE WS-WORK-80(1:40) TO WS-HDR-CHAPTER-NAME
           ELSE
               MOVE WS-WORK-80(1:WS-WORK-LEN)
                   TO WS-HDR-CHAPTER-NAME(1:WS-WORK-LEN)
           END-IF

      *    Page eject via ASA '1'
           MOVE '1'           TO PRINT-ASA
           MOVE WS-HEADER-LINE TO PRINT-DATA
           WRITE PRINT-RECORD
           IF NOT PRINT-OK
               DISPLAY 'HEADER WRITE FAILED - STATUS: ' PRINT-STATUS
               MOVE 12 TO RETURN-CODE
               PERFORM 9000-TERMINATE
               STOP RUN
           END-IF

      *    Separator under header
           MOVE ' '            TO PRINT-ASA
           MOVE WS-SEPARATOR-LINE TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

      *    Blank line after separator
           MOVE SPACES TO PRINT-DATA
           PERFORM 8100-WRITE-PRINT-LINE

      *    Reset line counter - 3 lines consumed by header block
           MOVE 3 TO CURRENT-LINE-NUMBER.

      *================================================================*
       9000-TERMINATE.
      *================================================================*
           CLOSE SCRIPTURE-FILE
           CLOSE PRINT-FILE.

      *================================================================*
      * END OF PROGRAM THINK                                           *
      * CONDITION CODE 0000 IS THE ONLY ACCEPTABLE OUTCOME            *
      * AMEN.                                                          *
      *================================================================*
