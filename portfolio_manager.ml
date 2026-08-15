type stock = {
  symbol : string;
  quantity : int;
  purchase_price : float;
  current_price : float;
}

type portfolio = stock list

(* Add a stock to the portfolio *)
let add_stock (stock : stock) (portfolio : portfolio) : portfolio =
  stock :: portfolio

(* Remove a stock by symbol *)
let rec remove_stock symbol portfolio =
  match portfolio with
  | [] -> []
  | stock :: rest ->
      if stock.symbol = symbol then
        rest
      else
        stock :: remove_stock symbol rest

(* Update the current price of a stock *)
let rec update_price symbol new_price portfolio =
  match portfolio with
  | [] -> []
  | stock :: rest ->
      if stock.symbol = symbol then
        { stock with current_price = new_price } :: rest
      else
        stock :: update_price symbol new_price rest

(* Find a stock using an option value *)
let rec find_stock symbol portfolio =
  match portfolio with
  | [] -> None
  | stock :: rest ->
      if stock.symbol = symbol then
        Some stock
      else
        find_stock symbol rest

(* Calculate gain or loss for an individual stock *)
let stock_gain_loss stock =
  (stock.current_price -. stock.purchase_price)
  *. float_of_int stock.quantity

(* Calculate total current portfolio value *)
let rec total_portfolio_value portfolio =
  match portfolio with
  | [] -> 0.0
  | stock :: rest ->
      (stock.current_price *. float_of_int stock.quantity)
      +. total_portfolio_value rest

(* Calculate overall gain or loss *)
let rec overall_gain_loss portfolio =
  match portfolio with
  | [] -> 0.0
  | stock :: rest ->
      stock_gain_loss stock +. overall_gain_loss rest

(* Print one stock *)
let print_stock stock =
  let gain_loss = stock_gain_loss stock in
  Printf.printf
    "Symbol: %s | Quantity: %d | Purchase Price: $%.2f | Current Price: $%.2f | Gain/Loss: $%.2f\n"
    stock.symbol
    stock.quantity
    stock.purchase_price
    stock.current_price
    gain_loss

(* Display the complete portfolio *)
let view_portfolio portfolio =
  let rec display stocks =
    match stocks with
    | [] -> ()
    | stock :: rest ->
        print_stock stock;
        display rest
  in
  match portfolio with
  | [] -> print_endline "Portfolio is empty."
  | _ -> display portfolio

(* Sample stocks *)
let apple = {
  symbol = "AAPL";
  quantity = 10;
  purchase_price = 180.00;
  current_price = 195.00;
}

let microsoft = {
  symbol = "MSFT";
  quantity = 5;
  purchase_price = 400.00;
  current_price = 420.00;
}

let tesla = {
  symbol = "TSLA";
  quantity = 8;
  purchase_price = 250.00;
  current_price = 235.00;
}

(* Initial portfolio *)
let initial_portfolio = []

let portfolio1 = add_stock apple initial_portfolio
let portfolio2 = add_stock microsoft portfolio1
let portfolio3 = add_stock tesla portfolio2

(* Helper function for comparing floating-point values *)
let float_equal a b =
  abs_float (a -. b) < 0.01

(* Deliverable 2 Test Cases *)
let () =
  print_endline "========================================";
  print_endline "FINANCIAL PORTFOLIO MANAGER TEST CASES";
  print_endline "========================================";

  (* Test 1: Add Stock *)
  print_endline "\nTEST 1 - Add Stock";
  if List.length portfolio3 = 3 then
    print_endline "PASS: AAPL, MSFT, and TSLA were added successfully."
  else
    print_endline "FAIL: Stock addition test failed.";

  (* Test 2: View Portfolio *)
  print_endline "\nTEST 2 - View Portfolio";
  view_portfolio portfolio3;
  print_endline "PASS: Portfolio displayed successfully.";

  (* Test 3: Individual Gain/Loss *)
  print_endline "\nTEST 3 - Individual Gain/Loss";
  let apple_gain = stock_gain_loss apple in
  Printf.printf "AAPL Gain/Loss: $%.2f\n" apple_gain;
  if float_equal apple_gain 150.00 then
    print_endline "PASS: Individual gain/loss calculated correctly."
  else
    print_endline "FAIL: Individual gain/loss calculation is incorrect.";

  (* Test 4: Total Portfolio Value *)
  print_endline "\nTEST 4 - Total Portfolio Value";
  let total_value = total_portfolio_value portfolio3 in
  Printf.printf "Total Portfolio Value: $%.2f\n" total_value;
  if float_equal total_value 5930.00 then
    print_endline "PASS: Total portfolio value is correct."
  else
    print_endline "FAIL: Total portfolio value is incorrect.";

  (* Test 5: Overall Gain/Loss *)
  print_endline "\nTEST 5 - Overall Gain/Loss";
  let total_gain = overall_gain_loss portfolio3 in
  Printf.printf "Overall Gain/Loss: $%.2f\n" total_gain;
  if float_equal total_gain 130.00 then
    print_endline "PASS: Overall gain/loss is correct."
  else
    print_endline "FAIL: Overall gain/loss is incorrect.";

  (* Test 6: Update Existing Stock *)
  print_endline "\nTEST 6 - Update Existing Stock";
  let updated_portfolio = update_price "AAPL" 205.00 portfolio3 in
  begin
    match find_stock "AAPL" updated_portfolio with
    | Some stock ->
        Printf.printf "Updated AAPL Price: $%.2f\n" stock.current_price;
        if float_equal stock.current_price 205.00 then
          print_endline "PASS: AAPL price updated successfully."
        else
          print_endline "FAIL: AAPL price was not updated correctly."
    | None ->
        print_endline "FAIL: AAPL was not found."
  end;

  (* Test 7: Remove Existing Stock *)
  print_endline "\nTEST 7 - Remove Existing Stock";
  let reduced_portfolio = remove_stock "MSFT" updated_portfolio in
  begin
    match find_stock "MSFT" reduced_portfolio with
    | None ->
        print_endline "PASS: MSFT was removed successfully."
    | Some _ ->
        print_endline "FAIL: MSFT was not removed."
  end;

  (* Test 8: Remove Missing Stock *)
  print_endline "\nTEST 8 - Edge Case: Remove Missing Stock";
  let missing_remove = remove_stock "GOOG" reduced_portfolio in
  if List.length missing_remove = List.length reduced_portfolio then
    print_endline "PASS: GOOG was not found. Portfolio remains unchanged."
  else
    print_endline "FAIL: Portfolio changed when removing missing GOOG.";

  (* Test 9: Update Missing Stock *)
  print_endline "\nTEST 9 - Edge Case: Update Missing Stock";
  let missing_update = update_price "NVDA" 150.00 reduced_portfolio in
  begin
    match find_stock "NVDA" missing_update with
    | None ->
        print_endline "PASS: NVDA was not found. Portfolio remains unchanged."
    | Some _ ->
        print_endline "FAIL: NVDA should not exist in the portfolio."
  end;

  (* Test 10: Find Existing Stock *)
  print_endline "\nTEST 10 - Pattern Matching with Option";
  begin
    match find_stock "TSLA" portfolio3 with
    | Some stock ->
        Printf.printf "PASS: Found stock %s using Some value.\n" stock.symbol
    | None ->
        print_endline "FAIL: TSLA should have been found."
  end;

  (* Test 11: Find Missing Stock *)
  print_endline "\nTEST 11 - Missing Stock with Option";
  begin
    match find_stock "AMZN" portfolio3 with
    | None ->
        print_endline "PASS: AMZN returned None because it is not in the portfolio."
    | Some _ ->
        print_endline "FAIL: AMZN should not exist in the portfolio."
  end;

  (* Test 12: Empty Portfolio *)
  print_endline "\nTEST 12 - Empty Portfolio";
  view_portfolio initial_portfolio;
  if float_equal (total_portfolio_value initial_portfolio) 0.00 then
    print_endline "PASS: Empty portfolio handled correctly."
  else
    print_endline "FAIL: Empty portfolio calculation is incorrect.";

  print_endline "\n========================================";
  print_endline "TESTING COMPLETE";
  print_endline "========================================"