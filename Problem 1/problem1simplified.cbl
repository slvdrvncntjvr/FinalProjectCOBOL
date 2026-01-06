       IDENTIFICATION DIVISION.
        PROGRAM-ID. FACULTY.
        ENVIRONMENT DIVISION.
        INPUT-OUTPUT SECTION.
        FILE-CONTROL.
                SELECT OUTFILE ASSIGN TO "FACULTY.TXT".
        DATA DIVISION.
        FILE SECTION.
        FD OUTFILE.
        01 OUTREC.
                05 FILLER PIC X(80).
        WORKING-STORAGE SECTION.
        01 REC-OUT.
                05 FNO-OUT PIC 9(10).
                05 FNAME PIC X(25).
                05 FTNAME PIC X(20).
                05 DNAME PIC X(22).
                05 HEAN PIC X(15).
                05 UA-OUT PIC Z9.
                05 LPE-OUT PIC X(17).
        01 TOTALS.
                05 PCTR PIC 999 VALUE 0.
                05 TRCTR PIC 999 VALUE 0.
                05 PTCTR PIC 999 VALUE 0.
                05 PCTR-OUT PIC ZZ9.
                05 TRCTR-OUT PIC ZZ9.
                05 PTCTR-OUT PIC ZZ9.
        01 INITIALIZATION.
                05 FNO PIC 9(10) VALUE 0.
                05 FTYPE PIC X(2).
                05 DCODE PIC X(2).
                05 GCODE PIC X.
                05 GNAME PIC X(6).
                05 HEAC PIC X(2).
                05 UA PIC 9(2) VALUE 0.
                05 LPE PIC X(2).
                05 ANS PIC X.
                05 WS-VALID PIC 9 VALUE 0.
                05 WS-VALIDANS PIC 9 VALUE 0.
        PROCEDURE DIVISION.
        MAIN-RTN.
                OPEN OUTPUT OUTFILE.
                PERFORM PROCESS-RTN THRU PROCESS-END
                    UNTIL WS-VALIDANS = 1.
                PERFORM FINISH-RTN THRU FINISH-END.
                STOP RUN.                         
        PROCESS-RTN.
                DISPLAY "====================================".
                DISPLAY "COLLEGE OF COMPUTER MANAGEMENT".
                DISPLAY "AND INFORMATION TECHNOLOGY".
                DISPLAY "FACULTY PROFILE".
                DISPLAY "====================================".
                MOVE 0 TO WS-VALID.
                DISPLAY "FACULTY NO: " WITH NO ADVANCING.
                ACCEPT FNO.
                MOVE FNO TO FNO-OUT.
                DISPLAY "FACULTY NAME: " WITH NO ADVANCING.
                ACCEPT FNAME.
                DISPLAY "FACULTY TYPE (PE/TR/PT): " WITH NO ADVANCING.
                PERFORM F-RTN.
                MOVE 0 TO WS-VALID.
                DISPLAY "FACULTY TYPE NAME: " FTNAME.
                DISPLAY "DEPARTMENT CODE (CS/IT): " WITH NO ADVANCING.
                PERFORM D-RTN.
                MOVE 0 TO WS-VALID.
                DISPLAY "DEPARTMENT NAME: " DNAME.
                DISPLAY "GENDER CODE (M/F): " WITH NO ADVANCING.
                PERFORM G-RTN.
                MOVE 0 TO WS-VALID.
                DISPLAY "GENDER NAME: " GNAME.
                DISPLAY "HIGHEST EDUCATIONAL ATTAINMENT CODE "
      -         "(DD/MD/BD): " WITH NO ADVANCING.
                PERFORM H-RTN.
                MOVE 0 TO WS-VALID.      
                DISPLAY "LATEST PERFORMANCE EVALUATION "
      -         "(SA/VS/OT): " WITH NO ADVANCING.
                PERFORM P-RTN.
                WRITE OUTREC FROM REC-OUT.
                DISPLAY "INPUT ANOTHER RECORD(Y/N)? " WITH NO ADVANCING.
                PERFORM ANS-RTN THRU ANS-END.
        PROCESS-END.
        F-RTN.
                ACCEPT FTYPE.
                IF FTYPE = 'PE' OR FTYPE = 'pe'
                        MOVE "PERMANENT" TO FTNAME
                        ADD 1 TO PCTR
                        MOVE 1 TO WS-VALID
                ELSE
                IF FTYPE = 'TR' OR FTYPE = 'tr'
                        MOVE "TEMPORARY REGULAR" TO FTNAME
                        ADD 1 TO TRCTR
                        MOVE 1 TO WS-VALID
                ELSE
                IF FTYPE = 'PT' OR FTYPE = 'pt'
                        MOVE "PART TIMER" TO FTNAME
                        ADD 1 TO PTCTR
                        MOVE 1 TO WS-VALID
                ELSE
                        DISPLAY "INVALID INPUT. TRY AGAIN."
                        DISPLAY "FACULTY TYPE (PE/TR/PT): " 
      -                     WITH NO ADVANCING
                        PERFORM F-RTN.
        F-END.
        D-RTN.
                ACCEPT DCODE.
                IF DCODE = 'CS' OR DCODE = 'cs'
                        MOVE "COMPUTER SCIENCE" TO DNAME
                        MOVE 1 TO WS-VALID
                ELSE
                IF DCODE = 'IT' OR DCODE = 'it'
                        MOVE "INFORMATION TECHNOLOGY" TO DNAME
                        MOVE 1 TO WS-VALID
                ELSE
                        DISPLAY "INVALID INPUT. TRY AGAIN."
                        DISPLAY "DEPARTMENT CODE (CS/IT): " 
      -                     WITH NO ADVANCING
                        PERFORM D-RTN.
        D-END.
        G-RTN.
                ACCEPT GCODE.
                IF GCODE = 'M' OR GCODE = 'm'
                        MOVE "MALE" TO GNAME
                        MOVE 1 TO WS-VALID
                ELSE
                IF GCODE = 'F' OR GCODE = 'f'
                        MOVE "FEMALE" TO GNAME
                        MOVE 1 TO WS-VALID
                ELSE
                        DISPLAY "INVALID INPUT. TRY AGAIN."
                        DISPLAY "GENDER CODE (M/F): " WITH NO ADVANCING
                        PERFORM G-RTN.
        G-END.
        H-RTN.
                ACCEPT HEAC.
                IF HEAC = 'DD' OR HEAC = 'dd'
                        MOVE "DOCTORAL DEGREE" TO HEAN
                        MOVE 1 TO WS-VALID
                        DISPLAY "NO OF UNITS TO BE ASSIGNED: " 
      -                     WITH NO ADVANCING
                        IF FTYPE = 'PT' OR FTYPE = 'pt'
                                PERFORM BD-RTN
                        ELSE
                                PERFORM DD-RTN
                ELSE
                IF HEAC = 'MD' OR HEAC = 'md'
                        MOVE "MASTER DEGREE" TO HEAN
                        MOVE 1 TO WS-VALID
                        DISPLAY "NO OF UNITS TO BE ASSIGNED: " 
      -                     WITH NO ADVANCING
                        IF FTYPE = 'PT' OR FTYPE = 'pt'
                                PERFORM BD-RTN
                        ELSE
                                PERFORM MD-RTN
                ELSE
                IF HEAC = 'BD' OR HEAC = 'bd'
                        MOVE "BACHELOR DEGREE" TO HEAN
                        MOVE 1 TO WS-VALID
                        DISPLAY "NO OF UNITS TO BE ASSIGNED: " 
      -                     WITH NO ADVANCING
                        PERFORM BD-RTN
                ELSE
                        DISPLAY "INVALID INPUT. TRY AGAIN."
                        DISPLAY "HIGHEST EDUCATIONAL ATTAINMENT CODE "
      -                 "(DD/MD/BD): " WITH NO ADVANCING
                        PERFORM H-RTN.
        H-END.
        DD-RTN.
                ACCEPT UA.       
                IF UA > 42 OR UA < 36
                        DISPLAY "INVALID UNITS (36-42). TRY AGAIN."
                        DISPLAY "NO OF UNITS TO BE ASSIGNED: " 
      -                     WITH NO ADVANCING
                        PERFORM DD-RTN.
        DD-END.
        MD-RTN.
                ACCEPT UA.
                IF UA > 33  OR UA < 18
                        DISPLAY "INVALID UNITS (18-33). TRY AGAIN."
                        DISPLAY "NO OF UNITS TO BE ASSIGNED: " 
      -                     WITH NO ADVANCING
                        PERFORM MD-RTN.
        MD-END.
        BD-RTN.
                ACCEPT UA.
                IF UA > 15 OR UA < 3
                        DISPLAY "INVALID UNITS (3-15). TRY AGAIN."
                        DISPLAY "NO OF UNITS TO BE ASSIGNED: " 
      -                     WITH NO ADVANCING
                        PERFORM BD-RTN.
        BD-END.
        P-RTN.
                ACCEPT LPE.
                IF LPE = 'SA' OR LPE = 'sa'
                        MOVE "SATISFACTORY" TO LPE-OUT
                        MOVE 1 TO WS-VALID
                ELSE
                IF LPE = 'VS' OR LPE = 'vs'
                        MOVE "VERY SATISFACTORY" TO LPE-OUT
                        MOVE 1 TO WS-VALID
                ELSE
                IF LPE = 'OT' OR LPE = 'ot'
                        MOVE "OUTSTANDING" TO LPE-OUT
                        MOVE 1 TO WS-VALID
                ELSE
                        DISPLAY "INVALID INPUT. TRY AGAIN."
                        DISPLAY "LATEST PERFORMANCE EVALUATION "
      -                 "(SA/VS/OT): " WITH NO ADVANCING
                        PERFORM P-RTN.
        P-END.

        ANS-RTN.
                ACCEPT ANS.
                IF ANS = 'Y' OR ANS = 'y'
                        PERFORM PROCESS-RTN THRU PROCESS-END
                ELSE IF ANS = 'N' OR ANS = 'n'
                        MOVE 1 TO WS-VALIDANS
                ELSE
                        DISPLAY "INVALID INPUT (Y/N). TRY AGAIN."
                        DISPLAY "INPUT ANOTHER RECORD(Y/N)? " 
      -                     WITH NO ADVANCING
                        PERFORM ANS-RTN THRU ANS-END.
        ANS-END.
        FINISH-RTN.
                MOVE PCTR TO PCTR-OUT.
                MOVE TRCTR TO TRCTR-OUT.
                MOVE PTCTR TO PTCTR-OUT.
                DISPLAY "====================================".
                DISPLAY "SUMMARY".
                DISPLAY "====================================".
                DISPLAY "TOTAL NUMBER OF PERMANENT: " PCTR-OUT.
                DISPLAY "TOTAL NUMBER OF TEMPO: " TRCTR-OUT.
                DISPLAY "TOTAL NUMBER OF PART TIME: " PTCTR-OUT.
                CLOSE OUTFILE.                                                                
        FINISH-END.
        END PROGRAM FACULTY.
