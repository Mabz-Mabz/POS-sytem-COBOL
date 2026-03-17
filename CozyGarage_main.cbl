      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Notes:
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CozyGarage_main.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT Food_data ASSIGN TO "Food_file.dat"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS Food_key
               FILE STATUS IS file-status.

       DATA DIVISION.
       FILE SECTION.
       FD Food_data.
       01 Food.
          02 Food_key PIC 9(4).
          02 Receipt_record PIC X(150).

       WORKING-STORAGE SECTION.
       01 choice PIC 9.
       01 flag PIC A.
       01 EOF-FLAG PIC A VALUE 'N'. *> end of file flag
       01 file-status PIC XX.
       01 next-id PIC 9(4).
       01 OrderDetails PIC X(150). *> used in the linkage in the Menu

       01 payment-string PIC X(100).
       01 total-price PIC 9(5).
       01 payment PIC 9(5).
       01 change PIC 9(5).
       01 total-priceZ PIC Z(5).
       01 paymentZ PIC Z(5).
       01 changeZ PIC Z(5).
       01 total-priceAlp PIC X(5).
       01 paymentAlp PIC X(5).
       01 changeAlp PIC X(5).

       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
           OPEN INPUT Food_data
           IF file-status = "35"  *> if file not found, it creates the file
               OPEN OUTPUT Food_data
               CLOSE Food_data
           END-IF

           OPEN I-O Food_data

           PERFORM UNTIL choice = 5
               DISPLAY "------Main_Menu_Bean_Hopper------"
               DISPLAY "1. Place an Order"
               DISPLAY "2. View Order"
               DISPLAY "3. Delete Order"
               DISPLAY "4. Payment"
               DISPLAY "5. Go Back"
               DISPLAY "---------------------------------"
               DISPLAY "Enter your choice: " WITH NO ADVANCING
               ACCEPT choice

               EVALUATE choice
                   WHEN 1
             CALL 'CozyGarage_Menu' USING OrderDetails total-price

                   WHEN 2
                       PERFORM viewOrder
                   WHEN 3
                       PERFORM deleteOrder
                   WHEN 4
                       PERFORM paymentPara
                   WHEN OTHER
                       DISPLAY "Invalid option"
               END-EVALUATE
           END-PERFORM

           CLOSE Food_data
           GOBACK.

       writePara.
           PERFORM readLast
           STRING
               X"0A"
               X"0A"
               FUNCTION TRIM(OrderDetails) DELIMITED BY SIZE
               FUNCTION TRIM(payment-string) DELIMITED BY SIZE
               INTO Receipt_record
           END-STRING
           WRITE Food
               INVALID KEY
                   DISPLAY "WRITE FAILED - DUPLICATE KEY: " Food_key
           END-WRITE.

       *> Read last id for consistent incrementation
       readLast.
           MOVE 0 TO next-id
           MOVE 'N' TO flag
           *> Reset file pointer to start
           CLOSE Food_data
           OPEN INPUT Food_data
               PERFORM UNTIL flag = 'Y'
                   READ Food_data
                       AT END
                           MOVE 'Y' TO flag
                       NOT AT END
                           MOVE Food_key TO next-id
                   END-READ
               END-PERFORM
           CLOSE Food_data
           OPEN I-O Food_data
           ADD 1 TO next-id
           MOVE next-id TO Food_key.

       viewOrder.
           MOVE 'N' TO EOF-FLAG
           CLOSE Food_data
           OPEN INPUT Food_data

           PERFORM UNTIL EOF-FLAG = 'Y'
               READ Food_data
                   AT END MOVE 'Y' TO EOF-FLAG
                   NOT AT END
                       DISPLAY "Product ID: " Food_key
                       DISPLAY "Order Details: " Receipt_record
               END-READ
           END-PERFORM

           CLOSE Food_data
           OPEN I-O Food_data.

       deleteOrder.
           DISPLAY "Enter Product Key to delete: " WITH NO ADVANCING
           ACCEPT Food_key
           DELETE Food_data
               INVALID KEY DISPLAY "INVALID KEY - Record not found"
           END-DELETE.

       paymentPara.
           MOVE total-price to total-priceZ
           MOVE FUNCTION TRIM(total-priceZ) TO total-priceAlp
           PERFORM UNTIL payment >= total-price
               DISPLAY "Total Price: " total-priceAlp
               DISPLAY "Enter Payment: " WITH NO ADVANCING
               ACCEPT payment
           END-PERFORM

           COMPUTE change = payment - total-price

           MOVE payment to paymentZ
           MOVE change to changeZ

           MOVE FUNCTION TRIM(paymentZ) TO paymentAlp
           MOVE FUNCTION TRIM(changeZ) TO changeAlp
               STRING
                   X"0A"
                   "Total: " total-priceAlp
                   X"0A"
                   "Payment: " paymentAlp
                   X"0A"
                   "Change: " changeAlp
                   INTO payment-string
               END-STRING
           DISPLAY payment-string
           PERFORM writePara.
