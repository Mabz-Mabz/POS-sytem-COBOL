      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. Employee_checkIn.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT Employee_data ASSIGN TO
           "Employee_file.dat"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS Employee_ID
               FILE STATUS IS WS-FILE-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  Employee_data.
       01  Password           PIC 9(4).
       01  em_data.
           02 Employee_ID     PIC X(20).
           02 employee_name   PIC X(80).
           02 check_in.
               03 year        PIC X(4).
               03 month       PIC X(2).
               03 DY          PIC X(2).
               03 hour        PIC X(2).
               03 minute      PIC X(2).

       WORKING-STORAGE SECTION.
       01 pass_confirm PIC X.
       01 WS-FILE-STATUS     PIC XX.
       01 option             PIC 9.
       01 em_exists          PIC X.

       01 WScheck-in.
           02 FULL-DATE      PIC X(21).

       01 WS-LIST-LINE.
           02 FILLER      PIC X VALUE "|".
           02 FILLER      PIC X VALUE SPACE.
           02 WS-ID       PIC X(8).
           02 FILLER      PIC X(3) VALUE " | ".
           02 WS-NAME     PIC X(14).
           02 FILLER      PIC X(3) VALUE " | ".
           02 WS-DATE     PIC X(10).
           02 FILLER      PIC X(3) VALUE " | ".
           02 WS-TIME     PIC X(5).
           02 FILLER      PIC X(2) VALUE " |".

       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
           OPEN I-O Employee_data
           MOVE "00" TO WS-FILE-STATUS
           MOVE 0 TO option

           PERFORM UNTIL option = 5
               PERFORM Clear-Screen

               DISPLAY "-----------------------------------------------"
               DISPLAY "        EMPLOYEE CHECK-IN SYSTEM"
               DISPLAY "-----------------------------------------------"
               DISPLAY "1. Employee Registration"
               DISPLAY "2. Time-In"
               DISPLAY "3. Employee Check-in List"
               DISPLAY "4. Delete an Employee"
               DISPLAY "5. Return"
               DISPLAY "-----------------------------------------------"
               ACCEPT option

               PERFORM Clear-Screen

               EVALUATE option
                   WHEN 1 PERFORM Register
                   WHEN 2 PERFORM Time_in
                   WHEN 3 PERFORM Display_all
                   WHEN 4 PERFORM DeleteUser
                   WHEN 5 DISPLAY "Returning..."
                   WHEN OTHER DISPLAY "Invalid Option"
               END-EVALUATE

               DISPLAY "Press ENTER to continue..."
               ACCEPT FULL-DATE
           END-PERFORM

           CLOSE Employee_data
           GOBACK.

       Clear-Screen.
           DISPLAY X'1B' & "[2J"
           DISPLAY X'1B' & "[H"
           EXIT.

       *> ============================
       *> EMPLOYEE REGISTRATION
       *> ============================
       Register.
           PERFORM cleardate
           DISPLAY "--------------------------------------------------"
           DISPLAY " EMPLOYEE REGISTRATION"
           DISPLAY "--------------------------------------------------"
           DISPLAY "Enter Employee Name: "
           ACCEPT employee_name

           DISPLAY "Enter Employee ID: "
           ACCEPT Employee_ID

           IF employee_name = SPACES OR Employee_ID = SPACES
               DISPLAY "Invalid Name or ID"
               EXIT PARAGRAPH
           END-IF

           WRITE em_data
               INVALID KEY
                   DISPLAY "ID already exists"
               NOT INVALID KEY
                   DISPLAY "Employee registered successfully"
           END-WRITE
           EXIT.

       *> ============================
       *> TIME-IN EMPLOYEE
       *> ============================
       Time_in.
           MOVE 'Y' TO em_exists

           DISPLAY "+------------------------------------------------+"
           DISPLAY "| TIME-IN                                        |"
           DISPLAY "+------------------------------------------------+"
           DISPLAY "Enter your Registered ID: "
           ACCEPT Employee_ID

           READ Employee_data
               INVALID KEY
                   MOVE 'N' TO em_exists
           END-READ

           IF em_exists = 'N'
               DISPLAY "Invalid Employee ID"
           ELSE
               PERFORM Get_date
               REWRITE em_data
               END-REWRITE

               DISPLAY "-----------------------------------------------"
               DISPLAY " TIME-IN INFORMATION"
               DISPLAY "-----------------------------------------------"
               DISPLAY "Employee Name : " employee_name
               DISPLAY "Employee ID   : " Employee_ID
               DISPLAY "Date          : " year "-" month "-" DY
               DISPLAY "Time          : " hour ":" minute
               DISPLAY "-----------------------------------------------"
           END-IF
           EXIT.

       *> ============================
       *> DISPLAY ALL EMPLOYEES
       *> ============================
       Display_all.
           MOVE SPACES TO Employee_ID
           MOVE "00" TO WS-FILE-STATUS

           START Employee_data KEY IS >= Employee_ID
               INVALID KEY
                   DISPLAY "+--------------------------------------+"
                   DISPLAY "| No records found                     |"
                   DISPLAY "+--------------------------------------+"
                   EXIT PARAGRAPH
           END-START

           DISPLAY "+----------+----------------+------------+-------+"
           DISPLAY "| EMP ID   | NAME           | DATE       | TIME  |"
           DISPLAY "+----------+----------------+------------+-------+"

           PERFORM UNTIL WS-FILE-STATUS = "10"
               READ Employee_data NEXT RECORD
                   AT END
                       MOVE "10" TO WS-FILE-STATUS
                   NOT AT END
                       MOVE Employee_ID(1:8)    TO WS-ID
                       MOVE employee_name(1:14) TO WS-NAME

                       STRING
                           year  DELIMITED BY SIZE
                           "-"   DELIMITED BY SIZE
                           month DELIMITED BY SIZE
                           "-"   DELIMITED BY SIZE
                           DY    DELIMITED BY SIZE
                       INTO WS-DATE
                       END-STRING

                       STRING
                           hour   DELIMITED BY SIZE
                           ":"    DELIMITED BY SIZE
                           minute DELIMITED BY SIZE
                       INTO WS-TIME
                       END-STRING

                       DISPLAY WS-LIST-LINE
               END-READ
           END-PERFORM

           DISPLAY "+----------+----------------+------------+-------+"
           DISPLAY "| END OF LIST                                    |"
           DISPLAY "+------------------------------------------------+"
           EXIT.

       DeleteUser.
           CALL 'savepass' USING pass_confirm
           PERFORM Clear-Screen
           IF pass_confirm = 'Y'
           DISPLAY "+------------------------------------------------+"
           DISPLAY "| DELETE EMPLOYEE                                |"
           DISPLAY "+------------------------------------------------+"
           DISPLAY "Enter Employee ID to delete: "
           ACCEPT Employee_ID

           READ Employee_data
               INVALID KEY
                   DISPLAY "Employee not found"
               NOT INVALID KEY
                   DELETE Employee_data
                       INVALID KEY
                           DISPLAY "Delete failed"
                       NOT INVALID KEY
                           DISPLAY "Employee deleted successfully"
                   END-DELETE
           END-READ

           ELSE
               DISPLAY "Invalid Password"

               END-IF
           EXIT.

       *> ============================
       *> GET CURRENT DATE & TIME
       *> ============================
       Get_date.
           PERFORM cleardate
           MOVE FUNCTION CURRENT-DATE TO FULL-DATE

           MOVE FULL-DATE(1:4)  TO year
           MOVE FULL-DATE(5:2)  TO month
           MOVE FULL-DATE(7:2)  TO DY
           MOVE FULL-DATE(9:2)  TO hour
           MOVE FULL-DATE(11:2) TO minute

           EXIT.

       cleardate.
           MOVE SPACES  TO year
           MOVE SPACES  TO month
           MOVE SPACES  TO DY
           MOVE SPACES  TO hour
           MOVE SPACES  TO minute

           EXIT.

       END PROGRAM Employee_checkIn.
