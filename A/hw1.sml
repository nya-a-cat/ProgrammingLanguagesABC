(* CSE 341 / Coursera Programming Languages *)
(* Homework 1: Calendar Dates (Part A) *)
(* *)
(* You will write 11 functions to solve problems regarding calendar dates. *)
(* A date is represented as a tuple: (year, month, day). *)
(* Example: (2013, 1, 20) represents January 20th, 2013. *)

(* 
   IMPORTANT: 
   1. You must not use syntax or libraries we have not covered yet.
      - NO higher-order functions (map, filter, fold, etc.)
      - NO let-expressions (unless you are sure you know how they work, 
        but they are not required for this assignment).
   2. You should use basic list functions: null, hd, tl, :: (cons).
   3. You should use recursion.
*)


(* Problem 1: is_older *)
(* Write a function is_older that takes two dates (year, month, day). *)
(* It evaluates to true if the first argument is strictly older than the *)
(* second argument. (i.e., comes before the second date). *)
(* If the two dates are the same, the result is false. *)
(* Type: (int * int * int) * (int * int * int) -> bool *)

fun is_older (date1 : int * int * int, date2 : int * int * int) =
    if date1 = date2 then false
    else if #1 date1 < #1 date2 then true
    else if #1 date1 > #1 date2 then false
    else (* year1 = year2 *)
        if #2 date1 < #2 date2 then true
        else if #2 date1 > #2 date2 then false
        else (* month1 = month2 *)
            if #3 date1 < #3 date2 then true
            else false

(* Problem 2: number_in_month *)
(* Write a function number_in_month that takes a list of dates and a month *)
(* (an integer). It returns how many dates in the list are in the given month.*)
(* Type: (int * int * int) list * int -> int *)

fun number_in_month (dates : (int * int * int) list, month : int) =
    if null dates then 0
    else if #2 (hd dates) = month then 1 + number_in_month (tl dates, month)
    else number_in_month (tl dates, month)

(* Problem 3: number_in_months *)
(* Write a function number_in_months that takes a list of dates and a *)
(* list of months (i.e., an int list). *)
(* It returns the number of dates in the list of dates that are in any of the*)
(* months in the list of months. *)
(* Assume the list of months has no number repeated. *)
(* Type: (int * int * int) list * int list -> int *)

fun number_in_months (dates : (int * int * int) list, months : int list) =
    if null months then 0
    else number_in_month (dates, hd months) + number_in_months (dates, tl months)

(* Problem 4: dates_in_month *)
(* Write a function dates_in_month that takes a list of dates and a month. *)
(* It returns a list holding the dates from the argument list of dates that *)
(* are in the month. The returned list should contain elements in the order *)
(* they were originally. *)
(* Type: (int * int * int) list * int -> (int * int * int) list *)

fun dates_in_month (dates : (int * int * int) list, month : int) =
    if null dates then []
    else if #2 (hd dates) = month then (hd dates) :: dates_in_month (tl dates, month)
    else dates_in_month (tl dates, month)

(* Problem 5: dates_in_months *)
(* Write a function dates_in_months that takes a list of dates and a list *)
(* of months. It returns a list holding the dates from the argument list of *)
(* dates that are in any of the months in the list of months. *)
(* Assume the list of months has no number repeated. *)
(* Type: (int * int * int) list * int list -> (int * int * int) list *)

fun dates_in_months (dates : (int * int * int) list, months : int list) =
    if null months then []
    else dates_in_month (dates, hd months) @ dates_in_months (dates, tl months)

(* Problem 6: get_nth *)
(* Write a function get_nth that takes a list of strings and an int n. *)
(* It returns the n-th element of the list. *)
(* NOTE: The first element is the 1st element (not 0th). *)
(* You may assume the list has enough elements. *)
(* Type: string list * int -> string *)

fun get_nth (strings : string list, n : int) =
if n = 1 then hd strings
else get_nth (tl strings, n - 1)

(* Problem 7: date_to_string *)
(* Write a function date_to_string that takes a date and returns a string *)
(* of the form "January 20, 2013" (for example). *)
(* Use the operator ^ for concatenating strings. *)
(* Use the library function Int.toString to convert integers to strings. *)
(* Use the provided month_names list below. *)
(* Type: (int * int * int) -> string *)

val month_names = ["January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December"]

fun date_to_string (year, month, day) =
    get_nth (month_names, month) ^ " " ^ Int.toString(day) ^ ", " ^ Int.toString(year)

(* Problem 8: number_before_reaching_sum *)
(* Write a function number_before_reaching_sum that takes an int (sum) *)
(* and an int list. It returns an int n such that the first n elements *)
(* of the list add to less than sum, but the first n + 1 elements of the *)
(* list add to sum or more. *)
(* Assume the entire list sums to more than the passed in sum, *)
(* and assume all numbers in the list are positive. *)
(* Type: int * int list -> int *)

fun number_before_reaching_sum (sum : int, numbers : int list) =
    if sum <= hd numbers then 0
    else 1 + number_before_reaching_sum (sum - hd numbers, tl numbers)

(* Problem 9: what_month *)
(* Write a function what_month that takes a day of year (an int between *)
(* 1 and 365) and returns what month that day is in (1 for January, etc.).*)
(* Use the provided days_in_months list below. *)
(* Type: int -> int *)

val days_in_months = [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31]

fun what_month (day_of_year : int) =
    1 + number_before_reaching_sum (day_of_year, days_in_months)


(* Problem 10: month_range *)
(* Write a function month_range that takes two days of the year, day1 and *)
(* day2, and returns an int list [m1, m2, ..., mn] where m1 is the month *)
(* of day1, m2 is the month of day1 + 1, ..., and mn is the month of day2.*)
(* The range is inclusive. If day1 > day2, return []. *)
(* Type: int * int -> int list *)

fun month_range (day1 : int, day2 : int) =
    if day1 > day2 then []
    else what_month day1 :: month_range (day1 + 1, day2)


(* Problem 11: oldest *)
(* Write a function oldest that takes a list of dates and evaluates to *)
(* an (int * int * int) option. *)
(* It evaluates to NONE if the list has no dates. *)
(* It evaluates to SOME d if the date d is the oldest date in the list. *)
(* Type: (int * int * int) list -> (int * int * int) option *)

fun oldest_helper (dates : (int * int * int) list) =
    if null (tl dates) then hd dates
    else if is_older (hd dates, oldest_helper (tl dates)) then hd dates
    else oldest_helper (tl dates)

fun oldest (dates : (int * int * int) list) =
    if null dates then NONE
    else SOME (oldest_helper dates)


(* Problem 12: cumulative_sum *)
(* Write a function cumulative_sum that takes a list of numbers and returns *)
(* a list of the partial sums of these numbers. *)
(* Example: cumulative_sum [12,27,13] = [12,39,52] *)
(* Hint: Use a helper function that takes two arguments. *)
(* Type: int list -> int list *)

fun cumulative_sum_helper (nums : int list, sum : int) =
    if null nums then []
    else (sum + hd nums) :: cumulative_sum_helper (tl nums, sum + hd nums)

fun cumulative_sum (numbers : int list) =
    cumulative_sum_helper (numbers, 0)

(* Challenge Problems (Optional) *)

(* 
   Problem 13: number_in_months_challenge
   Write a version of number_in_months that works properly even if the
   list of months contains duplicates.
   (Hint: Remove duplicates, then use previous work.)
*)

fun filter_month (nums : int list, m : int) =
    if null nums then []
    else if hd nums = m then filter_month (tl nums, m)
    else (hd nums) :: filter_month (tl nums, m)

fun remove_dups (months : int list) =
    if null months then []
    else (hd months) :: remove_dups (filter_month (tl months, hd months))

fun number_in_months_challenge (dates : (int * int * int) list, months : int list) =
    number_in_months (dates, remove_dups months)

(* 
   Problem 14: dates_in_months_challenge
   Write a version of dates_in_months that works properly even if the
   list of months contains duplicates.
   (Hint: Remove duplicates, then use previous work.)
*)

fun dates_in_months_challenge (dates : (int * int * int) list, months : int list) =
    dates_in_months (dates, remove_dups months)

(* 
   Problem 15: reasonable_date
   Write a function reasonable_date that takes a date and determines if it
   describes a real date in the common era. A "real date" has a positive year
   (year 0 did not exist), a month between 1 and 12, and a day appropriate for
   the month. Solutions should properly handle leap years.
   Leap years are years that are either divisible by 400 or divisible by 4
   but not divisible by 100.
   Type: (int * int * int) -> bool
*)

fun is_leap_year (y : int) =
    (y mod 400 = 0) orelse (y mod 4 = 0 andalso y mod 100 <> 0)

fun days_in_month_max (year : int, month : int) =
    if month = 1 then 31
    else if month = 2 then (if is_leap_year year then 29 else 28)
    else if month = 3 then 31
    else if month = 4 then 30
    else if month = 5 then 31
    else if month = 6 then 30
    else if month = 7 then 31
    else if month = 8 then 31
    else if month = 9 then 30
    else if month = 10 then 31
    else if month = 11 then 30
    else if month = 12 then 31
    else 0

fun reasonable_date (year, month, day) =
    year > 0 andalso month >= 1 andalso month <= 12 andalso day >= 1 andalso day <= days_in_month_max (year, month)
