      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. savepass IS INITIAL.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT passkey ASSIGN TO "Password.dat"
           ORGANIZATION IS INDEXED
           ACCESS MODE IS DYNAMIC
           RECORD KEY IS passcode
           FILE STATUS IS WS-FILE-STATUS.

       DATA DIVISION.
       FILE SECTION.
           FD passkey.
           01 passcode PIC X(50).

       WORKING-STORAGE SECTION.
           01 input_pass PIC X(50).
           01 admin_code PIC X(50) VALUE "AdminCodeReset".
           01 confirm_reset PIC X VALUE 'N'.
           01 choice PIC 9(1).
           01 WS-FILE-STATUS PIC XX.
           01 EOF PIC X VALUE 'N'.

       LINKAGE SECTION.
           01 pass_confirm PIC X.

       PROCEDURE DIVISION USING pass_confirm.

       Clear-Screen.
           DISPLAY X'1B' & "[2J"
           DISPLAY X'1B' & "[H"
           EXIT.
       MAIN-PROCEDURE.
           OPEN I-O passkey

            PERFORM UNTIL choice = 4
            DISPLAY "---------------------------"
            DISPLAY "1. Enter Password to delete employee"
            DISPLAY "2. Forgot Password"
            DISPLAY "3. Register a Password"
            DISPLAY "4. Exit"
            DISPLAY "---------------------------"
            DISPLAY "Enter Number: "
            ACCEPT choice
            PERFORM Clear-Screen

            EVALUATE choice
            WHEN 1
            DISPLAY "Enter the password:"
            ACCEPT passcode

            READ passkey
            INVALID KEY DISPLAY "Invalid Password"

            NOT INVALID KEY
               MOVE 'Y' TO pass_confirm
               EXIT PERFORM

            WHEN 2
            DISPLAY "Input admin code to reset: "
            ACCEPT input_pass

            IF input_pass IS EQUAL TO admin_code
                   PERFORM UNTIL EOF = 'Y'
                       READ passkey
                       AT END
                           MOVE 'Y' TO EOF

                       NOT AT END
                           DELETE passkey RECORD
                           END-DELETE
                       END-READ
                   END-PERFORM

                   DISPLAY "Enter a new Password: "
                   ACCEPT input_pass

                   WRITE passcode FROM input_pass
                   END-WRITE

                   DISPLAY "Password Saved!"
                   MOVE 'Y' TO confirm_reset

             ELSE
                 DISPLAY "Invalid admin code"
                 END-IF

            WHEN 3
            IF confirm_reset = 'Y'
                DISPLAY "A password alerady exists"

            ELSE
            START passkey KEY IS >= passcode
               INVALID KEY MOVE 'Y' TO EOF
               NOT INVALID KEY MOVE 'N' TO EOF
            END-START

            IF EOF = 'Y'
                DISPLAY "Enter a password"
                ACCEPT input_pass
                MOVE input_pass TO passcode
                WRITE passcode
                END-WRITE
                DISPLAY "Password Saved!"
            ELSE
                DISPLAY "Unable to register a password"

                END-IF
                   END-IF

            WHEN 4
            DISPLAY "Exiting program"
            MOVE 'N' TO pass_confirm

            WHEN OTHER
            DISPLAY "Invalid input"
            END-EVALUATE
            END-PERFORM
            CLOSE passkey.
            EXIT PROGRAM.

       END PROGRAM savepass.
