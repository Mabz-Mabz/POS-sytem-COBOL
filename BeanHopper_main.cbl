      ******************************************************************
      * Leader: Cabasug, Francis Dale Steven M.
      * Members: Mabalo, Jeremiah E.
      *          Reniva, Miggi Miguel C.
      *          Ramos, John Renz F.
      * Date Finished:  January 9, 2026
      * Purpose: Bean Hopper POS System
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. BeanHopper_sys.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT Coffee_data ASSIGN TO "Coffee_file.txt"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS Coffee_key
               FILE STATUS IS file-status.
       DATA DIVISION.
       FILE SECTION.
       FD Coffee_data.
       01 coffee.
           02 coffee_key PIC 9(4).
           02 coffee_date PIC 9(8).
           02 Receipt_record PIC X(750).
           02 total PIC 9(10).
       WORKING-STORAGE SECTION.
       *> System Variables
       01 choice PIC 9.
       01 EOF-FLAG PIC A VALUE 'N'.
       01 file-status PIC XX.
       01 tally-status PIC XX.
       01 next-id PIC 9(4).
       01 OrderDetails PIC X(500).
       01 vchoice PIC 9 VALUE 0.
       01 key-input PIC X(4).

       01 flag PIC X.

       *> Receipt Variables
       01 payment-string PIC X(500).
       01 total-price PIC 9(5).
       01 payment PIC 9(5).
       01 change PIC 9(5).
       01 total-priceZ PIC Z(5).
       01 paymentZ PIC Z(5).
       01 changeZ PIC Z(5).
       01 total-priceAlp PIC X(5).
       01 paymentAlp PIC X(5).
       01 changeAlp PIC X(5).

       *>tallying variables
       01 WS-Date PIC 9(8).
       01 daily-total PIC 9(10) VALUE 0.
       01 daily-totalZ PIC Z(10).
       01 daily-totalX PIC X(10).

       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
           *> Ensure files exist, creates one if it doesn't
           OPEN INPUT Coffee_data
           IF file-status = "35" *> 35 = file doesn't exist
               OPEN OUTPUT Coffee_data
               CLOSE Coffee_data
           END-IF

           OPEN I-O Coffee_data
           MOVE 0 TO choice

           *> Main menu
           PERFORM UNTIL choice = 6
               MOVE 0 TO payment
               DISPLAY "------Main_Menu_Bean_Hopper------"
               DISPLAY "1. Place an Order"
               DISPLAY "2. View Order"
               DISPLAY "3. Delete Order"
               DISPLAY "4. Payment"
               DISPLAY "5. Employee Checkin"
               DISPLAY "6. Exit"
               DISPLAY "---------------------------------"
               DISPLAY "Enter your choice: " WITH NO ADVANCING
               ACCEPT choice
               PERFORM ClearScreen

               EVALUATE choice
                   WHEN 1
                       MOVE SPACES TO OrderDetails
                       MOVE 0 TO total-price
                       CALL 'BeanHopper_Menu' USING
                           OrderDetails total-price
                   WHEN 2
                       PERFORM viewOrder
                   WHEN 3
                       PERFORM deleteOrder
                   WHEN 4
                       PERFORM paymentPara
                   WHEN 5
                       CALL 'Employee_checkIn'
                   WHEN 6
                       DISPLAY "Exiting program..."
                   WHEN OTHER
                       DISPLAY "Invalid Output"
               END-EVALUATE
           END-PERFORM
           CLOSE Coffee_data
           STOP RUN.

       *> Writes the record after payment
       *> Uses readlast paragraph for automatic incrementation of KEY/ID
       writePara.
       PERFORM readLast
       MOVE SPACES TO Receipt_record

       MOVE total-price TO total
       MOVE FUNCTION CURRENT-DATE (1:8) TO coffee_date
       STRING
        FUNCTION TRIM(coffee_date) DELIMITED BY SIZE
        X"0A"
        FUNCTION TRIM(OrderDetails) DELIMITED BY SIZE
        X"0A"
        FUNCTION TRIM(payment-string) DELIMITED BY SIZE
        INTO Receipt_record
       END-STRING

       WRITE coffee
        INVALID KEY
            DISPLAY "WRITE FAILED"
       END-WRITE.



       *> Views all record
       viewAllOrder.
           MOVE 'N' TO EOF-FLAG
           CLOSE Coffee_data
           OPEN INPUT Coffee_data
           PERFORM UNTIL EOF-FLAG = 'Y'
               READ Coffee_data
                   AT END MOVE 'Y' TO EOF-FLAG
                   NOT AT END
                       DISPLAY "--------------------------------"
                       DISPLAY "Product ID: " coffee_key
                       DISPLAY "Order Details: " FUNCTION
                       TRIM(Receipt_record)
                       DISPLAY "--------------------------------"
               END-READ
           END-PERFORM
           CLOSE Coffee_data
           OPEN I-O Coffee_data.



       *>Menu for view order
       viewOrder.
           PERFORM ClearScreen
           MOVE 0 TO vchoice
           PERFORM UNTIL vchoice = 3
               DISPLAY "---View Order-----"
               DISPLAY "1 View all Order"
               DISPLAY "2 View Date tally"
               DISPLAY "3 Go back"
               DISPLAY "------------------"
               DISPLAY "Enter Choice: " WITH NO ADVANCING
               ACCEPT vchoice
               EVALUATE vchoice
                   WHEN 1 PERFORM viewAllOrder
                   WHEN 2 PERFORM ViewDailySales
                   WHEN 3 EXIT PERFORM
                   WHEN OTHER DISPLAY "Invalid Input"
               END-EVALUATE
           END-PERFORM.

       *>Views tally for daily sales
       *> checks if the inputed date is equal to the date in the Coffee_data
       *> if InputtedDate = Coffee Date, it displays the data
       ViewDailySales.
           DISPLAY "Enter Date (YYYYMMDD): " WITH NO ADVANCING
           ACCEPT WS-Date
           MOVE 'N' TO EOF-FLAG
           CLOSE Coffee_data
           OPEN INPUT Coffee_data
           MOVE 0 TO daily-total
           PERFORM UNTIL EOF-FLAG = 'Y'
            READ Coffee_data
                AT END MOVE 'Y' TO EOF-FLAG
                NOT AT END
                    IF WS-Date = coffee_date
                        DISPLAY "Order: " FUNCTION TRIM(Receipt_record)
                        ADD total TO daily-total
                    END-IF
            END-READ
           END-PERFORM
           IF daily-total = 0
            DISPLAY "No orders for date " WS-Date
           ELSE
               MOVE daily-total TO total-priceZ
               MOVE FUNCTION TRIM(total-priceZ) TO daily-totalX
            DISPLAY "Total sales for " WS-Date ": " daily-totalX
           END-IF
               CLOSE Coffee_data
           OPEN I-O Coffee_data.


       *> Deletes the data depends of the inputted key/id
       deleteOrder.
           DISPLAY "Enter Product Key to delete: " WITH NO ADVANCING
           ACCEPT key-input
           IF key-input IS NUMERIC
                 MOVE key-input TO coffee_key
                 DELETE Coffee_data
           ELSE
                DISPLAY "Invalid key"
           END-IF.

       *>Payment paragraph, loops if payment < total price
       *>if payment > price, it writes the coffee_data
       paymentPara.
           IF total-price <= 0
               DISPLAY "No Order to pay for"
               EXIT PARAGRAPH
           ELSE
           MOVE total-price TO total-priceZ
           MOVE FUNCTION TRIM(total-priceZ) TO total-priceAlp
           PERFORM UNTIL payment >= total-price
               DISPLAY "Total Price: " total-priceAlp
               DISPLAY "Enter Payment: " WITH NO ADVANCING
               ACCEPT payment
               IF payment < total-price
                   DISPLAY "Insufficient Payment! Please enter again."
               END-IF
           END-PERFORM

           COMPUTE change = payment - total-price
           MOVE payment TO paymentZ
           MOVE change TO changeZ
           MOVE FUNCTION TRIM(paymentZ) TO paymentAlp
           MOVE FUNCTION TRIM(changeZ) TO changeAlp

           STRING
               "Total: " total-priceAlp DELIMITED BY SIZE
               X"0A"                    DELIMITED BY SIZE
               "Payment: " paymentAlp   DELIMITED BY SIZE
               X"0A"                    DELIMITED BY SIZE
               "Change: " changeAlp     DELIMITED BY SIZE
               INTO payment-string
           END-STRING

           DISPLAY payment-string
           PERFORM writePara
           end-if.

       *> automatic incrementation of the key/id
       *> reads the last key/id then adds 1 for the new key
       readLast.
           MOVE 0 TO next-id
           MOVE 'N' TO flag
           *> Reset file pointer to start
           CLOSE Coffee_data
           OPEN INPUT Coffee_data
               PERFORM UNTIL flag = 'Y'
                   READ Coffee_data
                       AT END
                           MOVE 'Y' TO flag
                       NOT AT END
                           MOVE coffee_key TO next-id
                   END-READ
               END-PERFORM
           CLOSE Coffee_data
           OPEN I-O Coffee_data
           ADD 1 TO next-id
           MOVE next-id TO coffee_key.

       *> clears the screen
       ClearScreen.
               DISPLAY X"1B" & "[2J" & X"1B" & "[H".
