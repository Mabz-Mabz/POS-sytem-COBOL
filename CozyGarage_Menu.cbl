      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CozyGarage_Menu.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       LOCAL-STORAGE SECTION.
       *> Drink Options
       01 Main_ch PIC 99.
       01 Comfort_ch PIC 99.
       01 Silog_ch PIC 99.
       01 Sizzling_ch PIC 99.
       01 Special_ch PIC 99.
       01 Platter_ch PIC 99.
       01 Others_ch PIC 99.

       *> System Variables
       01 Item_num PIC 9(2).
       01 Price PIC 9(5)v99.
       01 Total_Price PIC 9(5).
       01 Type_ch PIC X.
       01 reset_count PIC 9(5) VALUE 1.
       01 coffee_count PIC 9(2) VALUE 0.
       01 ptr PIC 9(4) VALUE 1.

       *> Display Variables
       01 Supression PIC Z(5).
       01 Disp_it PIC X(7).
       01 Disp_it2 PIC X(7).
       01 counter PIC 9(4) VALUE 1.

       *> Coffee/Espresso
       01 Food_Table.
           02 Comfort OCCURS 9 TIMES.
               03 Comfort_lb PIC X(40).
               03 Comfort_pr PIC 9(3).

           02 Silog OCCURS 12 TIMES.
               03 silog_lb PIC X(40).
               03 silog_pr PIC 9(3).

           02 Sizzling OCCURS 9 TIMES.
               03 Sizzling_lb PIC X(40).
               03 Sizzling_pr PIC 9(3).

           02 Special OCCURS 4 TIMES.
               03 Special_lb PIC X(40).
               03 Special_pr PIC 9(3).

           02 Platter OCCURS 7 TIMES.
               03 Platter_lb PIC X(40).
               03 Platter_pr PIC 9(3).

           02 Others OCCURS 4 TIMES.
               03 Others_lb PIC X(40).
               03 Others_pr PIC 9(3).

       01 Track_order.
           02 order_array OCCURS 50 TIMES.
               03 Order_name PIC X(40).
               03 Order_Type PIC X(15).
               03 Order_qty PIC 9(3).
               03 Order_pr PIC 9(5).

       *> for String
       01 OrderDetailsTemp PIC X(500).
       01 tempProductType PIC X(150).
       01 tempProductQty PIC 9(5).
       01 tempProductPrice PIC 9(5).
       01 tempProductQtyAlp PIC X(5).
       01 tempProductPriceALp PIC X(5).
       01 tempProductQtyZ PIC Z(5).
       01 tempProductPriceZ PIC Z(5).
       01 tempProductName PIC X(50).
       LINKAGE SECTION.
       01 OrderDetails PIC X(150).
       01 Total-Price PIC 9(5).
       PROCEDURE DIVISION USING OrderDetails Total-Price.
       MOVE SPACES TO OrderDetailsTemp.
       ClearScreen.
               DISPLAY X"1B" & "[2J" & X"1B" & "[H".

       MAIN-PROCEDURE.
           MOVE ZERO TO Main_ch
           MOVE 0 TO Total-Price
           PERFORM UNTIL Main_ch = 8
           DISPLAY "----Main_Menu----"
           DISPLAY "1. Comfort Food"
           DISPLAY "2. Silog Classics"
           DISPLAY "3. Sizzling Rice Meals"
           DISPLAY "4. Cozy Garage Specials"
           DISPLAY "5. Cozy Garage Platter"
           DISPLAY "6. Others"
           DISPLAY "----Order_Functions----"
           DISPLAY "7. Reset Order"
           DISPLAY "8. Submit Order"
           DISPLAY "-----------------"
           DISPLAY "Enter Number: " WITH NO ADVANCING
           ACCEPT Main_ch
           PERFORM ClearScreen

           EVALUATE Main_ch
           WHEN 1 PERFORM Comfort_options
           WHEN 2 PERFORM SilogOptions
           WHEN 3 PERFORM SizzlingOptions
           WHEN 4 PERFORM SpecialsOptions
           WHEN 5 PERFORM PlatterOptions
           WHEN 6 PERFORM OthersOptions
           WHEN 7 PERFORM ResetOrder
           WHEN 8 DISPLAY "Exiting Menu" GOBACK
           WHEN OTHER DISPLAY "Invalid Option"
           END-EVALUATE

           END-PERFORM

            STOP RUN.

       Comfort_options.
           MOVE ZERO TO Comfort_ch
           PERFORM ComfortPrice.
           PERFORM UNTIL Comfort_ch = 10
           DISPLAY "----Comfort Food----"
           DISPLAY "1. Hotdog Bun: 50"
           DISPLAY "2. Hungarian Sausage Bun: 80"
           DISPLAY "3. Homemade Burger: 165"
           DISPLAY "4. Homemade Potato Cheese: 130"
           DISPLAY "5. Cheesy Bacon Nachos: 150"
           DISPLAY "6. Calamares: 165"
           DISPLAY "7. Baked Macaroni: 125"
           DISPLAY "8. Chicken Carbonara: 200"
           DISPLAY "9. Seafood Pasta: 240"
           DISPLAY "10. Return"
           DISPLAY "---------------------------"
           DISPLAY "Enter Number: " WITH NO ADVANCING
           ACCEPT Comfort_ch
           PERFORM ClearScreen

           IF Comfort_ch = 10
               DISPLAY "Returned to main..."
               EXIT PERFORM

           ELSE
               DISPLAY "How many orders: "
           ACCEPT Item_num
               MOVE Comfort_pr(Comfort_ch) TO Price
               MOVE Price TO tempProductPrice
               MOVE Item_num TO tempProductQty
               MOVE Comfort_lb (Comfort_ch) TO tempProductName
               PERFORM AddOrders
               PERFORM DisplayPrice

               END-IF
           END-PERFORM

            EXIT.

       SilogOptions.
           MOVE 0 TO Silog_ch
           PERFORM SilogPrice
           PERFORM UNTIL Silog_ch = 13
           DISPLAY "------Silog Classics--------"
           DISPLAY "1. Hotsilog: 100"
           DISPLAY "2. Tocilog: 110"
           DISPLAY "3. Danggitsilog: 115"
           DISPLAY "4. Hungsilog: 120"
           DISPLAY "5. Dried-Pusit Silog: 125"
           DISPLAY "6. Longsilog: 130"
           DISPLAY "7. Porksilog: 130"
           DISPLAY "8. Chicksilog: 130"
           DISPLAY "9. Cornsilog: 130"
           DISPLAY "10. Tapsilog: 130"
           DISPLAY "11. Spamsilog: 140"
           DISPLAY "12. Bangsilog: 150"
           DISPLAY "13. Return"
           DISPLAY "---------------------------"
           DISPLAY "Enter Number: " WITH NO ADVANCING
           ACCEPT Silog_ch
           PERFORM ClearScreen

              IF Silog_ch = 13
              DISPLAY "Returned to main..."
              EXIT PERFORM

           ELSE
               DISPLAY "How many orders: "
           ACCEPT Item_num
               MOVE silog_pr(Silog_ch) TO Price
               MOVE silog_lb(Silog_ch) TO Order_name(counter)
               MOVE Price TO tempProductPrice
               MOVE Item_num TO tempProductQty
               MOVE silog_lb (Silog_ch) TO tempProductName
               PERFORM AddOrders
               PERFORM DisplayPrice

               END-IF
               END-PERFORM
               EXIT.

       SizzlingOptions.
           MOVE 0 TO Sizzling_ch
           PERFORM SizzlingPrice
           PERFORM UNTIL Sizzling_ch = 10
           DISPLAY "--Sizzling Rice Meal--"
           DISPLAY "1. Sisig w/ Egg: 130"
           DISPLAY "2. Sizzling Hotdog: 130"
           DISPLAY "3. Sizzling Hungrian Sausage: 140"
           DISPLAY "4. Sizzling Mushroom Pepper Beef: 140"
           DISPLAY "5. Sizzling Burger & Mushroom Gravy: 140"
           DISPLAY "6. Sizzling Chicken: 140"
           DISPLAY "7. Sizzling Pork Loin: 140"
           DISPLAY "8. Sizzling Porkchop: 140"
           DISPLAY "9. Sizzling Squid w/ Onion & Bell Pepper: 140"
           Display "10. Return"
           DISPLAY "---------------------"
           DISPLAY "Enter Number: " WITH NO ADVANCING
           ACCEPT Sizzling_ch
           PERFORM ClearScreen

           IF Sizzling_ch = 10
              DISPLAY "Returned to main..."
              EXIT PERFORM

           ELSE
               DISPLAY "How many orders: "
           ACCEPT Item_num

               MOVE Sizzling_pr(Sizzling_ch) TO Price
               MOVE Sizzling_lb(Sizzling_ch) TO Order_name(counter)
               MOVE Price TO tempProductPrice
               MOVE Item_num TO tempProductQty
               MOVE Sizzling_lb (Sizzling_ch) TO tempProductName
               PERFORM AddOrders
               PERFORM DisplayPrice
           END-IF

           END-PERFORM
           EXIT.

       SpecialsOptions.
           MOVE 0 TO Special_ch
           PERFORM Special_Price
           PERFORM UNTIL Special_ch = 5
           DISPLAY "------Specials------"
           DISPLAY "***All items are served with Rice"
           DISPLAY "1. Baked Mussels: 135"
           DISPLAY "2. Pares Retiro: 140"
           DISPLAY "3. Pares Retoro with Chicaron Bulaklak: 175"
           DISPLAY "4. Cheesy Garlic Shrimp: 170"
           DISPLAY "5. Return"
           DISPLAY "-------------------"
           DISPLAY "Enter Number: " WITH NO ADVANCING
           ACCEPT Special_ch
           PERFORM ClearScreen

           IF Special_ch = 5
              DISPLAY "Returned to main..."
              EXIT PERFORM

           ELSE
               DISPLAY "How many orders: "
               ACCEPT Item_num

               IF Special_ch < 6
                   MOVE Special_pr(Special_ch) TO Price
                   MOVE Special_lb(Special_ch) TO Order_name(counter)
                   MOVE Price TO tempProductPrice
                   MOVE Item_num TO tempProductQty
                   MOVE Special_lb (Special_ch) TO tempProductName
                   PERFORM AddOrders
                   PERFORM DisplayPrice
           END-IF

           END-PERFORM
           EXIT.

       PlatterOptions.
           MOVE 0 TO Platter_ch
           PERFORM PlatterPrice
           PERFORM UNTIL Platter_ch = 8
           DISPLAY "----Garage Platter----"
           DISPLAY "1. Sizzling Hotdog: 150"
           DISPLAY "2. Sizzling Sisig: 200"
           DISPLAY "3. Chicharon Bulaklak: 200"
           DISPLAY "4. Baked Mussels(30 pcs): 220"
           DISPLAY "5. Sweet & Spicy Buttered Shrimp: 350"
           DISPLAY "6. Mixed Seafood Platter (Sharing): 350"
           DISPLAY "7. Mixed Seafood Platter (Family): 700"
           DISPLAY "8. Return"
           DISPLAY "------------------------"
           DISPLAY "Enter Number: " WITH NO ADVANCING
           ACCEPT Platter_ch
           PERFORM ClearScreen

           IF Platter_ch = 8
               DISPLAY "Returned to main..."
               EXIT PERFORM

           ELSE
               DISPLAY "How many orders: "
               ACCEPT Item_num

               MOVE Platter_lb(Platter_ch) TO Order_name(counter)
               MOVE Platter_pr(Platter_ch) TO Price
               MOVE Price TO tempProductPrice
               MOVE Item_num TO tempProductQty
               MOVE Platter_lb (Platter_ch) TO tempProductName
               PERFORM AddOrders
               PERFORM DisplayPrice

               END-IF

           END-PERFORM
           EXIT.

       OthersOptions.
           MOVE 0 TO Others_ch
           PERFORM OthersPrice
           PERFORM UNTIL Others_ch = 5
           DISPLAY "------Others------"
           DISPLAY "1. Garlic Rice: 25"
           DISPLAY "2. Sunny Side Up Egg: 20"
           DISPLAY "3. Cheese Sauce: 20"
           DISPLAY "4. Bottled Water: 15"
           DISPLAY "5. Return"
           DISPLAY "------------------------"
           DISPLAY "Enter Number: " WITH NO ADVANCING
           ACCEPT Others_ch
           PERFORM ClearScreen

           IF Others_ch = 5
               DISPLAY "Returned to main..."
               EXIT PERFORM

           ELSE
               DISPLAY "How many orders: "
               ACCEPT Item_num

               MOVE Others_lb(Others_ch) TO Order_name(counter)
               MOVE Others_pr(Others_ch) TO Price
               MOVE Price TO tempProductPrice
               MOVE Item_num TO tempProductQty
               MOVE Others_lb (Others_ch) TO tempProductName
               PERFORM AddOrders
               PERFORM DisplayPrice

               END-IF

           END-PERFORM
           EXIT.

       *> Drinks Prices
       ComfortPrice.
               MOVE "Hotdog Bun" TO Comfort_lb(1)
               MOVE 50 TO Comfort_pr(1)

               MOVE "Hungrian Sausage Bun" TO Comfort_lb(2)
               MOVE 80 TO Comfort_pr(2)

               MOVE "Homemade Burger" TO Comfort_lb(3)
               MOVE 130 TO Comfort_pr(3)

               MOVE "Homemade Potato Cheese" TO Comfort_lb(4)
               MOVE 130 TO Comfort_pr(4)

               MOVE "Cheesy Bacon Nachos" TO Comfort_lb(5)
               MOVE 150 TO Comfort_pr(5)

               MOVE "Calamares" TO Comfort_lb(6)
               MOVE 165 TO Comfort_pr(6)

               MOVE "Baked Macaroni" TO Comfort_lb(7)
               MOVE 125 TO Comfort_pr(7)

               MOVE "Chicken Carbonara" TO Comfort_lb(8)
               MOVE 200 TO Comfort_pr(8).

               MOVE "Seafood Pasta" TO Comfort_lb(9)
               MOVE 240 TO Comfort_pr(9).

       SilogPrice.
           MOVE "Hotsilog" TO silog_lb(1)
           MOVE 100 TO silog_pr(1)

           MOVE "Tocilog" TO silog_lb(2)
           MOVE 110 TO silog_pr(2)

           MOVE "Dangitsilog" TO silog_lb(3)
           MOVE 115 TO silog_pr(3)

           MOVE "Hungsilog" TO silog_lb(4)
           MOVE 120 TO silog_pr(4)

           MOVE "Dried-Pusit Silog" TO silog_lb(5)
           MOVE 125 TO silog_pr(5)

           MOVE "Longsilog" TO silog_lb(6)
           MOVE 130 TO silog_pr(6)

           MOVE "Porksilog" TO silog_lb(7)
           MOVE 130 TO silog_pr(7)

           MOVE "Chicksilog" TO silog_lb(8)
           MOVE 130 TO silog_pr(8)

           MOVE "Cornsilog" TO silog_lb(9)
           MOVE 130 TO silog_pr(9)

           MOVE "Tapsilog" TO silog_lb(10)
           MOVE 130 TO silog_pr(10)

           MOVE "Spamsilog" TO silog_lb(11)
           MOVE 140 TO silog_pr(11)

           MOVE "Bangsilog" TO silog_lb(12)
           MOVE 150 TO silog_pr(12).

       SizzlingPrice.
           MOVE "Sisig w/ Egg" TO Sizzling_lb(1)
           MOVE 130 TO Sizzling_pr(1)

           MOVE "Sizzling Hotdog" TO Sizzling_lb(2)
           MOVE 130 TO Sizzling_pr(2)

           MOVE "Sizzling Hungrian Sausage" TO Sizzling_lb(3)
           MOVE 140 TO Sizzling_pr(3)

           MOVE "Sizzling Mushroom Pepper Beef" TO Sizzling_lb(4)
           MOVE 140 TO Sizzling_pr(4)

           MOVE "Sizzling Burger & Mushroom Gravy" TO Sizzling_lb(5)
           MOVE 140 TO Sizzling_pr(5)

           MOVE "Sizzling Chicken" TO Sizzling_lb(6)
           MOVE 140 TO Sizzling_pr(6)

           MOVE "Sizzling Pork Loin" TO Sizzling_lb(7)
           MOVE 140 TO Sizzling_pr(7)

           MOVE "Sizzling Porkchop" TO Sizzling_lb(8)
           MOVE 140 TO Sizzling_pr(8)

           MOVE "Sizzling Squid w/ Onion & Bell Pepper" TO
           Sizzling_lb(9)
           MOVE 140 TO Sizzling_pr(9).

       Special_Price.
           MOVE "Baked Mussels" TO Special_lb(1)
           MOVE 135 TO Special_pr(1)

           MOVE "Pares Retiro" TO Special_lb(2)
           MOVE 140 TO Special_pr(2)

           MOVE "Pares Retiro with Chicharon Bulaklak" TO Special_lb(3)
           MOVE 175 TO Special_pr(3)

           MOVE "Cheesy Garlic Shrimp" TO Special_lb(4)
           MOVE 170 TO Special_pr(4).

       PlatterPrice.
           MOVE "Sizzling Hotdog" TO Platter_lb(1)
           MOVE 150 TO Platter_pr(1)

           MOVE "Sizzling Sisig" TO Platter_lb(2)
           MOVE 200 TO Platter_pr(2)

           MOVE "Chicharon Bulaklak" TO Platter_lb(3)
           MOVE 200 TO Platter_pr(3)

           MOVE "Baked Mussels" TO Platter_lb(4)
           MOVE 220 TO Platter_pr(4)

           MOVE "Sweet & Spicy Buttered Shrimp" TO Platter_lb(5)
           MOVE 350 TO Platter_pr(5)

           MOVE "Mixed Seafood Platter (Sharing)" TO Platter_lb(6)
           MOVE 350 TO Platter_pr(6)

           MOVE "Mixed Seafood Platter (Family)" TO Platter_lb(7)
           MOVE 700 TO Platter_pr(7).

       OthersPrice.
           MOVE "Garlic Rice" TO Others_lb (1)
           MOVE 25 TO Others_pr (1)

           MOVE "Sunny Side Up Egg" TO Others_lb (2)
           MOVE 20 TO Others_pr (2)

           MOVE "Cheese Sauce" TO Others_lb (3)
           MOVE 20 TO Others_pr (3)

           MOVE "Bottled Water" TO Others_lb (4)
           MOVE 15 TO Others_pr (4).

       AddOrders.
               PERFORM OrderTracker
               COMPUTE Total_Price = Total_Price + (Item_num * Price)
               MOVE Total_Price TO Total-Price
               MOVE Item_num TO Order_qty(counter)
               MOVE Price TO Order_pr(counter)
               ADD 1 TO counter
               EXIT.

       DisplayPrice.
              MOVE SPACES TO Disp_it
              MOVE SPACES TO Disp_it2
              MOVE ZEROES TO Supression

              MOVE Total_Price TO Supression
              MOVE Supression TO Disp_it
              MOVE FUNCTION TRIM(Disp_it) TO Disp_it2
              DISPLAY "Total Price: " Disp_it2

              STRING OrderDetailsTemp DELIMITED BY SIZE
              X"0A"
              "Total Price: " Disp_it2
              INTO OrderDetails
              END-STRING
              DISPLAY OrderDetails
              EXIT.

       ResetOrder.
           MOVE 0 TO Total-Price
           MOVE SPACES TO OrderDetailsTemp
           MOVE ZEROES TO Total_Price
           MOVE 1 TO counter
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
               " "
               FUNCTION TRIM(tempProductType) DELIMITED BY SIZE
               " * "
               FUNCTION TRIM(tempProductQtyAlp) DELIMITED BY SIZE
               " "
               FUNCTION TRIM(tempProductPriceALp) DELIMITED BY SIZE
               X"0A"
               INTO OrderDetailsTemp
               WITH POINTER ptr
           END-STRING.

       END PROGRAM CozyGarage_Menu.
