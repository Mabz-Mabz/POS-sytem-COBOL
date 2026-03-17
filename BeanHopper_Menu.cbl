      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. BeanHopper_Menu.
       ENVIRONMENT DIVISION.

       CONFIGURATION SECTION.
           SPECIAL-NAMES.
               CLASS DRINKTYPE IS "H", "I", "h", "i".
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       LOCAL-STORAGE SECTION.
       *> Drink Options
       01 userinput PIC X(2).
       01 Main_ch PIC 9.
       01 Coffee_ch PIC 9.
       01 Signature_ch PIC 9.
       01 Matcha_ch PIC 9.
       01 Ice_ch PIC 99.
       01 IceReg_ch PIC 99.
       01 Boba_ch PIC 9.

       *> System Variables
       01 Item_num PIC 9(2).
       01 Price PIC 9(5)v99.
       01 Total_Price PIC 9(5).
       01 Type_ch PIC X.
       01 counter PIC 9999 VALUE 1.
       01 reset_count PIC 9(5) VALUE 1.
       01 coffee_count PIC 9(2) VALUE 0.
       01 order-ptr PIC 9(5) VALUE 1.

       *> Display Variables
       01 Supression PIC Z(5).
       01 Disp_it PIC X(7).
       01 Disp_it2 PIC X(7).

       *> Coffee/Espresso
       01 Drinks_Table.
           02 Coffee OCCURS 7 TIMES.
           03 Coffee_lb PIC X(40).
           03 Cld_coffee PIC 9(3).
           03 Hot_coffee PIC 9(3).

           02 Signature OCCURS 4 TIMES.
           03 signature_lb PIC X(40).
           03 signature_cld PIC 9(3).
           03 signature_hot PIC 9(3).

           02 matcha OCCURS 5 TIMES.
           03 matcha_lb PIC X(40).
           03 matcha_cld PIC 9(3).
           03 matcha_hot PIC 9(3).

           02 IceBlended_cof OCCURS 5 TIMES.
           03 IceBlended_lb PIC X(40).
           03 IceBlended_pr PIC 9(3).

           02 IceBlended_reg OCCURS 5 TIMES.
           03 IceBlended_lbreg PIC X(40).
           03 IceBlended_prreg PIC 9(3).

           02 BobaTea OCCURS 6 TIMES.
           03 BobaTea_lb PIC X(40).
           03 BobaTea_pr PIC 9(3).

       *> for String
           01 ptr PIC 9(5) VALUE 1.
           01 OrderDetailsTemp PIC X(500).
           01 tempProductType PIC X(150).
           01 tempProductQty PIC 9(5).
           01 tempProductPrice PIC 9(5).
           01 tempProductQtyAlp PIC X(5).
           01 tempProductPriceALp PIC X(5).
           01 tempProductQtyZ PIC Z(5).
           01 tempProductPriceZ PIC Z(5).
           01 tempProductName PIC X(50).

       01 Track_order.
           02 order_array OCCURS 50 TIMES.
               03 Order_name PIC X(40).
               03 Order_Type PIC X(15).
               03 Order_qty PIC 9(3).
               03 Order_pr PIC 9(5).

       LINKAGE SECTION.
           01 OrderDetails PIC X(500).
           01 total-price PIC 9(5).
       PROCEDURE DIVISION USING OrderDetails total-price.
       ClearScreen.
               DISPLAY X"1B" & "[2J" & X"1B" & "[H".

       MAIN-PROCEDURE.
           MOVE ZERO TO Main_ch
           MOVE 1 TO ptr
           MOVE 1 TO order-ptr
           MOVE 1 TO counter
           MOVE SPACES TO OrderDetailsTemp
           MOVE 0 TO total-price
           MOVE 1 TO ptr
           MOVE 0 TO Total_Price
           MOVE 1 TO counter
           MOVE SPACES TO OrderDetailsTemp
           PERFORM UNTIL Main_ch = 7
           DISPLAY "----Main_Menu----"
           DISPLAY "1. Coffee and Espresso"
           DISPLAY "2. Signature Beverages"
           DISPLAY "3. Matcha Series"
           DISPLAY "4. Ice Blended"
           DISPLAY "5. Popping Boba Fruit Tea"
           DISPLAY "----Order_Functions----"
           DISPLAY "6. Reset Order"
           DISPLAY "7. Submit Order"
           DISPLAY "-----------------"
           DISPLAY "Enter Number: " WITH NO ADVANCING
           ACCEPT Main_ch
           PERFORM ClearScreen

           EVALUATE Main_ch
           WHEN 1 PERFORM Coffee_options
           WHEN 2 PERFORM SignatureOptions
           WHEN 3 PERFORM MatchaOptions
           WHEN 4 PERFORM IceBlendedOptions
           WHEN 5 PERFORM BobaOptions
           WHEN 6 PERFORM ResetOrder
           WHEN 7 DISPLAY "Exiting Menu" GOBACK
           WHEN OTHER DISPLAY "Invalid Option"
           END-EVALUATE

           END-PERFORM


            GOBACK.

       Coffee_options.
           MOVE ZERO TO Coffee_ch
           MOVE SPACES  TO userinput
           PERFORM CoffeePrice
           PERFORM UNTIL Coffee_ch = 8
           DISPLAY "----Coffee_and_Espresso----"
           DISPLAY "Hot 12oz | Iced  20oz"
           DISPLAY "1. Americano: Hot 80 | Iced 100"
           DISPLAY "2. Cafe Latte: Hot 120 | Iced 130"
           DISPLAY "3. Cappuccino: Hot 120 | Iced 130"
           DISPLAY "4. Dark Chocolate Mocha: Hot 130 | Iced 140"
           DISPLAY "5. White Choco Mocha: Hot 130 | Iced 140"
           DISPLAY "6. Spanish Latte Hot: 130 | Iced 140"
           DISPLAY "7. Caramel Macchiata: Hot 130 | Iced 140"
           DISPLAY "8. Return"
           DISPLAY "---------------------------"
           DISPLAY "Enter Number: " WITH NO ADVANCING
           ACCEPT userinput
           PERFORM ClearScreen
           EVALUATE userinput
           WHEN "1" THRU "8"
           MOVE userinput TO Coffee_ch

               IF Coffee_ch = 8
                   DISPLAY "Returned to main..."
                   EXIT PERFORM

                   ELSE
                   DISPLAY "How many orders: "
                   ACCEPT Item_num

                   DISPLAY "Hot(H) or Iced(I): " WITH NO ADVANCING
               ACCEPT Type_ch

                   PERFORM CheckInput

                   IF Type_ch = "H" or Type_ch = "h"
                   MOVE Hot_coffee(Coffee_ch) TO Price
                   MOVE Coffee_lb(Coffee_ch) TO Order_name(counter)
                   MOVE "Hot" TO Order_Type(counter)

                       MOVE Item_num TO tempProductQty
                   MOVE Price TO tempProductPrice
                   MOVE Coffee_lb(Coffee_ch) TO tempProductName
                   MOVE "Hot" TO tempProductType

                   IF counter > 10
                       DISPLAY "Order Limit Reached"
                   ELSE
                   PERFORM AddOrders
                   END-IF
                   PERFORM DisplayPrice

                   ELSE
                   MOVE Cld_coffee(Coffee_ch) TO Price
                   MOVE Coffee_lb(Coffee_ch) TO Order_name(counter)
                   MOVE "Iced" TO Order_Type(counter)

                       MOVE Item_num TO tempProductQty
                   MOVE Price TO tempProductPrice
                   MOVE Coffee_lb(Coffee_ch) TO tempProductName
                   MOVE "Iced" TO tempProductType

                   IF counter > 10
                       DISPLAY "Order Limit Reached"
                   ELSE
                   PERFORM AddOrders
                   END-IF
                   PERFORM DisplayPrice
               END-IF
                  END-IF
             WHEN OTHER
             DISPLAY "INVALID INPUT"
             END-EVALUATE
           END-PERFORM

            EXIT.

       SignatureOptions.
           MOVE 0 TO Signature_ch
           PERFORM SignaturePrice
           PERFORM UNTIL Signature_ch = 5
           DISPLAY "----Signature_Beverages----"
           DISPLAY "Hot 12oz | Iced 20oz"
           DISPLAY "1. Creme Brulee: Hot 130 | Iced 150"
           DISPLAY "2. Macadamia Nut Latte: Hot 130 | Iced 150"
           DISPLAY "3. Salted Caramel: Hot 130 | Iced 150"
           DISPLAY "4. Popcorn Cappuccino: Hot 130 | Iced 150"
           DISPLAY "5. Return"
           DISPLAY "---------------------------"
           DISPLAY "Enter Number: " WITH NO ADVANCING
           ACCEPT userinput
           PERFORM ClearScreen
           EVALUATE userinput
           WHEN "1" THRU "5"
           MOVE userinput TO Signature_ch

              IF Signature_ch = 5
              DISPLAY "Returned to main..."
              EXIT PERFORM

           ELSE
               DISPLAY "How many orders: "
           ACCEPT Item_num

           DISPLAY "Hot(H) or Iced(I): " WITH NO ADVANCING
           ACCEPT Type_ch

           PERFORM CheckInput

           IF Type_ch = "H" or Type_ch = "h"
               MOVE signature_hot(Signature_ch) TO Price
               MOVE signature_lb(Signature_ch) TO Order_name(counter)
               MOVE "Hot" TO Order_Type(counter)

               MOVE Item_num TO tempProductQty
               MOVE Price TO tempProductPrice
               MOVE signature_lb(Signature_ch) TO tempProductName
               MOVE "Hot" TO tempProductType

               IF counter > 10
                       DISPLAY "Order Limit Reached"
                   ELSE
                   PERFORM AddOrders
                   END-IF
                   PERFORM DisplayPrice

           ELSE
               MOVE signature_cld(Signature_ch) TO Price
               MOVE signature_lb(Signature_ch) TO Order_name(counter)
               MOVE "Iced" TO Order_Type(counter)

               MOVE Item_num TO tempProductQty
               MOVE Price TO tempProductPrice
               MOVE signature_lb(Signature_ch) TO tempProductName
               MOVE "Iced" TO tempProductType

               IF counter > 10
                       DISPLAY "Order Limit Reached"
                   ELSE
                   PERFORM AddOrders
                   END-IF
                   PERFORM DisplayPrice
           END-IF

               END-IF
             WHEN OTHER
             DISPLAY "INVALID INPUT"
             END-EVALUATE

               END-PERFORM
               EXIT.

       MatchaOptions.
           MOVE 0 TO Matcha_ch
           PERFORM MatchaPrice
           PERFORM UNTIL Matcha_ch = 6
           DISPLAY "----Matcha_Series----"
           DISPLAY "Hot 12oz | Iced 20oz"
           DISPLAY "1. Matcha Latte: Hot 130 | Iced 140"
           DISPLAY "2. White Chocolate Mocha: Hot 130 | Iced 150"
           DISPLAY "3. Strawberry Matcha: Hot 130 | Iced 150"
           DISPLAY "4. Espresso Matcha Latte: Hot 130 | Iced 150"
           DISPLAY "5. Green Tea Cream Frappe: Hot | Cold 20oz 150"
           Display "6. Return"
           DISPLAY "---------------------"
           DISPLAY "Enter Number: " WITH NO ADVANCING
           ACCEPT userinput
           PERFORM ClearScreen
           EVALUATE userinput
           WHEN "1" THRU "6"
           MOVE userinput TO Matcha_ch

           IF Matcha_ch = 6
              DISPLAY "Returned to main..."
              EXIT PERFORM

           ELSE
               DISPLAY "How many orders: "
           ACCEPT Item_num

           DISPLAY "Hot(H) or Iced(I): " WITH NO ADVANCING
           ACCEPT Type_ch

           PERFORM CheckInput

           IF Type_ch = "H" or Type_ch = "h"
               MOVE matcha_hot(Matcha_ch) TO Price
               MOVE matcha_lb(Matcha_ch) TO Order_name(counter)
               MOVE "Hot" TO Order_Type(counter)

               MOVE Item_num TO tempProductQty
               MOVE Price TO tempProductPrice
               MOVE matcha_lb(Matcha_ch) TO tempProductName
               MOVE "Hot" TO tempProductType

               IF counter > 10
                       DISPLAY "Order Limit Reached"
                   ELSE
                   PERFORM AddOrders
                   END-IF
                   PERFORM DisplayPrice

           ELSE
               MOVE matcha_cld(Matcha_ch) TO Price
               MOVE matcha_lb(Matcha_ch) TO Order_name(counter)
               MOVE "Iced" TO Order_Type(counter)

               MOVE Item_num TO tempProductQty
               MOVE Price TO tempProductPrice
               MOVE matcha_lb(Matcha_ch) TO tempProductName
               MOVE "Hot" TO tempProductType

               IF counter > 10
                       DISPLAY "Order Limit Reached"
                   ELSE
                   PERFORM AddOrders
                   END-IF
                   PERFORM DisplayPrice
           END-IF
           WHEN OTHER
             DISPLAY "INVALID INPUT"
             END-EVALUATE

           END-PERFORM
           EXIT.

       IceBlendedOptions.
           MOVE 0 TO Ice_ch
           PERFORM IceBlended_Price
           PERFORM UNTIL Ice_ch = 11
           DISPLAY "----Ice_Blended----"
           DISPLAY "| Coffee |"
           DISPLAY "1. Java Chip: 150"
           DISPLAY "2. Dark Chocolate Frappe: 150"
           DISPLAY "3. White Chocolate Frappe: 150"
           DISPLAY "4. Caramel Frappe: 150"
           DISPLAY "5. Chocolate Hazelnut: 150"
           DISPLAY " "
           DISPLAY "| Non-Coffee |"
           DISPLAY "6. Stawberries and Cream: 140"
           DISPLAY "7. Chocolate Chip Cream: 140"
           DISPLAY "8. Blueberry Yogurt: 140"
           DISPLAY "9. Strawberry Yogurt: 140"
           DISPLAY "10. Mixed Berries Yogurt: 140"
           DISPLAY "11. Return"
           DISPLAY "-------------------"
           DISPLAY "Enter Number: " WITH NO ADVANCING
           ACCEPT userinput
           PERFORM ClearScreen
           MOVE FUNCTION TRIM(userinput) TO Ice_ch
           EVALUATE Ice_ch
           WHEN 1 THRU 11
           MOVE userinput TO Ice_ch
           IF Ice_ch > 11
               DISPLAY "Invalid Option"
               GO TO IceBlendedOptions
               END-IF

           IF Ice_ch = 11
              DISPLAY "Returned to main..."
              EXIT PERFORM


           ELSE
               DISPLAY "How many orders: "
               ACCEPT Item_num

               *> For Cafinated Drinks
               IF Ice_ch < 6
                   MOVE IceBlended_pr(Ice_ch) TO Price
                   MOVE IceBlended_lb(Ice_ch) TO Order_name(counter)
                   MOVE "Caffienated" TO Order_Type(counter)

                   MOVE Item_num TO tempProductQty
                   MOVE Price TO tempProductPrice
                   MOVE IceBlended_lb(Ice_ch) TO tempProductName
                   MOVE "Caffienated" TO tempProductType

                   IF counter > 10
                       DISPLAY "Order Limit Reached"
                   ELSE
                   PERFORM AddOrders
                   END-IF
                   PERFORM DisplayPrice
               *> For Uncafinated Drinks
               ELSE
                   COMPUTE IceReg_ch = Ice_ch - 5
                   MOVE IceBlended_prreg(IceReg_ch) TO Price
                   MOVE IceBlended_lbreg(IceReg_ch) TO
                   Order_name(counter)
                   MOVE "Uncaffienated" TO Order_Type(counter)

                   MOVE Item_num TO tempProductQty
                   MOVE Price TO tempProductPrice
                   MOVE IceBlended_lbreg(IceReg_ch) TO tempProductName
                   MOVE "Uncaffienated" TO tempProductType

                   IF counter > 10
                       DISPLAY "Order Limit Reached"
                   ELSE
                   PERFORM AddOrders
                   END-IF
                   PERFORM DisplayPrice

               END-IF
           END-IF
           WHEN OTHER
             DISPLAY "INVALID INPUT"
             END-EVALUATE

           END-PERFORM
           EXIT.

       BobaOptions.
           MOVE 0 TO Boba_ch
           PERFORM BobaPrice
           PERFORM UNTIL Boba_ch = 7
           DISPLAY "----Popping_Boba_Tea----"
           DISPLAY "1. Mango: 110"
           DISPLAY "2. Strawberry: 110"
           DISPLAY "3. Blueberry: 110"
           DISPLAY "4. Kiwi: 110"
           DISPLAY "5. Pink Peach: 110"
           DISPLAY "6. Mixed Berries: 110"
           DISPLAY "7. Return"
           DISPLAY "------------------------"
           DISPLAY "Enter Number: " WITH NO ADVANCING
           ACCEPT userinput
           PERFORM ClearScreen
           EVALUATE userinput
           WHEN "1" THRU "7"
           MOVE FUNCTION TRIM(userinput) TO Boba_ch

           IF Boba_ch = 7
               DISPLAY "Returned to main..."
               EXIT PERFORM

           ELSE
               DISPLAY "How many orders: "
               ACCEPT Item_num

               MOVE BobaTea_lb(Boba_ch) TO Order_name(counter)
               MOVE BobaTea_pr(Boba_ch) TO Price
               MOVE "Iced" TO Order_Type(counter)

               MOVE Item_num TO tempProductQty
               MOVE Price TO tempProductPrice
               MOVE BobaTea_lb(Boba_ch) TO tempProductName
               MOVE "Iced" TO tempProductType

               IF counter > 10
                       DISPLAY "Order Limit Reached"
                   ELSE
                   PERFORM AddOrders
                   END-IF
                   PERFORM DisplayPrice

               END-IF
               WHEN OTHER
             DISPLAY "INVALID INPUT"
             END-EVALUATE

           END-PERFORM
           EXIT.

       *> Drinks Prices
       CoffeePrice.
               MOVE "Americano" TO Coffee_lb(1)
               MOVE 80 TO Hot_coffee(1)
               MOVE 100 TO Cld_coffee(1)

               MOVE "Cafe Latte" TO Coffee_lb(2)
               MOVE 120 TO Hot_coffee(2)
               MOVE 130 TO Cld_coffee(2)

               MOVE "Cappuccino" TO Coffee_lb(3)
               MOVE 120 TO Hot_coffee(3)
               MOVE 130 TO Cld_coffee(3)

               MOVE "Dark Chocolate Mocha" TO Coffee_lb(4)
               MOVE 120 TO Hot_coffee(4)
               MOVE 130 TO Cld_coffee(4)

               MOVE "White Chocolate Mocha" TO Coffee_lb(5)
               MOVE 120 TO Hot_coffee(5)
               MOVE 130 TO Cld_coffee(5)

               MOVE "Spanish Latte" TO Coffee_lb(6)
               MOVE 120 TO Hot_coffee(6)
               MOVE 130 TO Cld_coffee(6)

               MOVE "Caramel Macchiato" TO Coffee_lb(7)
               MOVE 120 TO Hot_coffee(7)
               MOVE 130 TO Cld_coffee(7).

       SignaturePrice.
           MOVE "Creme Brulee" TO signature_lb(1)
           MOVE 150 TO signature_cld(1)
           MOVE 130 TO signature_hot(1)

           MOVE "Macadamia Nut Latte" TO signature_lb(2)
           MOVE 150 TO signature_cld(2)
           MOVE 130 TO signature_hot(2)

           MOVE "Salted Caramel" TO signature_lb(3)
           MOVE 150 TO signature_cld(3)
           MOVE 130 TO signature_hot(3)

           MOVE "Popcorn Cappuccino" TO signature_lb(4)
           MOVE 150 TO signature_cld(4)
           MOVE 130 TO signature_hot(4).

       MatchaPrice.
           MOVE "Matcha Latte" TO matcha_lb(1)
           MOVE 130 TO matcha_hot(1)
           MOVE 140 TO matcha_cld(1)

           MOVE "White Chocolate Matcha" TO matcha_lb(2)
           MOVE 130 TO matcha_hot(2)
           MOVE 150 TO matcha_cld(2)

           MOVE "Strawberry Matcha" TO matcha_lb(3)
           MOVE 130 TO matcha_hot(3)
           MOVE 150 TO matcha_cld(3)

           MOVE "Espresso Matcha Latte" TO matcha_lb(4)
           MOVE 130 TO matcha_hot(4)
           MOVE 150 TO matcha_cld(4)

           MOVE "Green Tea Cream Frappe" TO matcha_lb(5)
           MOVE 150 TO matcha_hot(5)
           MOVE 150 TO matcha_cld(5).

       IceBlended_Price.
           MOVE "Java Chip" TO IceBlended_lb(1)
           MOVE 150 TO IceBlended_pr(1)

           MOVE "Dark Chocolate Frappe" TO IceBlended_lb(2)
           MOVE 150 TO IceBlended_pr(2)

           MOVE "White Chocolate Frappe" TO IceBlended_lb(3)
           MOVE 150 TO IceBlended_pr(3)

           MOVE "Caramel Frappe" TO IceBlended_lb(4)
           MOVE 150 TO IceBlended_pr(4)

           MOVE "Chocolate Hazelnut" TO IceBlended_lb(5)
           MOVE 150 TO IceBlended_pr(5)
           *> Non-Coffee
           MOVE "Strawberries and Cream" TO IceBlended_lbreg(1)
           MOVE 140 TO IceBlended_prreg(1)

           MOVE "Chocolate Chip Cream" TO IceBlended_lbreg(2)
           MOVE 140 TO IceBlended_prreg(2)

           MOVE "Blueberry Yogurt" TO IceBlended_lbreg(3)
           MOVE 140 TO IceBlended_prreg(3)

           MOVE "Strawberry Yogurt" TO IceBlended_lbreg(4)
           MOVE 140 TO IceBlended_prreg(4)

           MOVE "Mixed Berries Yogurt" TO IceBlended_lbreg(5)
           MOVE 140 TO IceBlended_prreg(5).

           BobaTea_Price.

       BobaPrice.
           MOVE "Mango" TO BobaTea_lb(1)
           MOVE 110 TO BobaTea_pr(1)

           MOVE "Straberry" TO BobaTea_lb(2)
           MOVE 110 TO BobaTea_pr(2)

           MOVE "Blueberry" TO BobaTea_lb(3)
           MOVE 110 TO BobaTea_pr(3)

           MOVE "Kiwi" TO BobaTea_lb(4)
           MOVE 110 TO BobaTea_pr(4)

           MOVE "Pink Peach" TO BobaTea_lb(5)
           MOVE 110 TO BobaTea_pr(5)

           MOVE "Mixed Berries" TO BobaTea_lb(6)
           MOVE 110 TO BobaTea_pr(6).

       AddOrders.
           PERFORM OrderTracker
               COMPUTE Total_Price = Total_Price + (Item_num * Price)
               MOVE Total_Price TO Total-Price
               MOVE Item_num TO Order_qty(counter)
               MOVE Price TO Order_pr(counter)
               ADD 1 TO counter
               EXIT.

       CheckInput.
              IF Type_ch IS DRINKTYPE
                 CONTINUE

              ELSE
                  DISPLAY "Invalid Option"
                  GO TO MAIN-PROCEDURE
                  END-IF
              EXIT.

       DisplayPrice.
              MOVE 1 TO order-ptr
              MOVE SPACES TO OrderDetails
              MOVE SPACES TO Disp_it
              MOVE SPACES TO Disp_it2
              MOVE ZEROES TO Supression

              MOVE Total_Price TO Supression
              MOVE Supression TO Disp_it
              MOVE FUNCTION TRIM(Disp_it) TO Disp_it2
              DISPLAY "Total Price: " Disp_it2

              STRING
                  OrderDetailsTemp DELIMITED BY SIZE
                  X"0A"            DELIMITED BY SIZE
                  "Total Price: "  DELIMITED BY SIZE
                  Disp_it2         DELIMITED BY SIZE
                  INTO OrderDetails
                  WITH POINTER order-ptr
              END-STRING
              DISPLAY OrderDetails
              EXIT.

       ResetOrder.
           MOVE SPACES TO OrderDetails
           MOVE 0 TO total-price
           MOVE SPACES TO OrderDetailsTemp
           MOVE ZEROES TO Total_Price
           MOVE 1 TO counter
           MOVE 1 TO ptr
           MOVE 1 TO order-ptr
           INITIALIZE Track_order
               REPLACING ALPHABETIC BY SPACES
               NUMERIC BY ZEROES
           DISPLAY "Order Reset"
           EXIT.

       OrderTracker.
           MOVE tempProductQty TO tempProductQtyZ
           MOVE tempProductPrice TO tempProductPriceZ
           MOVE tempProductQtyZ TO tempProductQtyAlp
           MOVE tempProductPriceZ TO tempProductPriceALp
           STRING
               FUNCTION TRIM(tempProductName) DELIMITED BY SIZE
               " " DELIMITED BY SIZE
               FUNCTION TRIM(tempProductType) DELIMITED BY SIZE
               " * " DELIMITED BY SIZE
               FUNCTION TRIM(tempProductQtyAlp) DELIMITED BY SIZE
               " " DELIMITED BY SIZE
               FUNCTION TRIM(tempProductPriceALp) DELIMITED BY SIZE
               X"0A" DELIMITED BY SIZE
               INTO OrderDetailsTemp
               WITH POINTER ptr
           END-STRING.
       END PROGRAM BeanHopper_Menu.
