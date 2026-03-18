(* CSE 341, Spring 2019, Assignment 2 *)
(* Name: ____________________________ *)
(* Due: Friday April 19, 11:00PM *)

(* 
   ASSIGNMENT OVERVIEW:
   This homework works with JSON data in SML. We will manipulate it, print it,
   and (optionally, as a challenge) parse it. We will also analyze real Seattle
   Police Department crime report data from near the U-District.
   
   JSON (JavaScript Object Notation) is a human-readable data serialization format.
   A JSON value is one of seven things:
   1. a number (floating point, e.g., 3.14 or -0.2)
   2. a string (e.g., "hello")
   3. false
   4. true
   5. null
   6. an array of JSON values (e.g., [1, "world", null])
   7. an object (key-value pairs, e.g., {"foo": 3.14, "bar": [1, "world", null]})
*)

(* 
   CONSTRAINT CHECKLIST:
   1. Use pattern-matching for all solutions.
   2. Do not use: null, hd, tl, isSome, valOf.
   3. Do not use the # character (record access).
   4. Do not use mutation.
   5. List order does not matter unless specifically stated.
*)

(* Provided datatype for JSON values *)
datatype json =
     Num of real
   | String of string
   | False
   | True
   | Null
   | Array of json list
   | Object of (string * json) list

(* Provided helper functions *)
fun int_to_real (i : int) : real = Real.fromInt i

fun real_abs (r : real) : real = 
    if r < 0.0 then ~r else r

fun real_to_string (r : real) : string = Real.toString r

fun strcmp (s1 : string, s2 : string) : int =
    if s1 < s2 then ~1
    else if s1 > s2 then 1
    else 0

fun dedup (xs : string list) : string list =
    let
        fun dedup_helper (xs : string list, acc : string list) : string list =
            case xs of
                [] => acc
              | x :: xs' => 
                    if List.exists (fn y => y = x) acc then
                        dedup_helper (xs', acc)
                    else
                        dedup_helper (xs', x :: acc)
    in
        List.rev (dedup_helper (xs, []))
    end

(* Sort strings for count_occurrences *)
fun sort_strings (xs : string list) : string list =
    case xs of
        [] => []
      | x :: xs' => 
            let fun insert_sorted (y : string, ys : string list) : string list =
                case ys of
                    [] => [y]
                  | z :: ys' => if y <= z then y :: ys else z :: insert_sorted (y, ys')
            in
                insert_sorted (x, sort_strings xs')
            end

(* ---------------------------------------------------------------------- *)

(* Problem 1: make_silly_json *)
(* 
   Type: int -> json
   
   Takes an int i and returns a json (Array of Objects).
   - Each object has two fields: "n" and "b"
   - Every object's "b" field holds True
   - "n" counts down from i.0 to 1.0
   - First object has "n" = i.0, second has (i-1).0, ..., last has 1.0
   - If i is 0, return empty array (Array [])
   - Assume i is not negative
   
   Example: make_silly_json 3 produces:
   Array [Object [("n", Num 3.0), ("b", True)],
          Object [("n", Num 2.0), ("b", True)],
          Object [("n", Num 1.0), ("b", True)]]
   
   Hint: Use a helper function and the provided int_to_real function.
   Sample solution: less than 10 lines.
*)
fun make_silly_json (i : int) : json = 
    let
        fun make_helper (n : int, acc : json list) : json list =
            if n <= 0 then acc
            else
                let val obj = Object [("n", Num (int_to_real n)), ("b", True)]
                in
                    make_helper (n - 1, obj :: acc)
                end
    in
        Array (make_helper (i, []))
    end



(* Problem 2: assoc *)
(* 
   Type: ''a * (''a * 'b) list -> 'b option
   
   Takes two arguments: a key k and a list of (key, value) pairs xs.
   Returns SOME v1 if (k1,v1) is the pair closest to the beginning
   of the list for which k and k1 are equal.
   Returns NONE if there is no such pair.
   
   Example: assoc ("b", [("a",1), ("b",2), ("c",3)]) = SOME 2
            assoc ("d", [("a",1), ("b",2), ("c",3)]) = NONE
   
   Sample solution: a few lines.
*)
fun assoc (k : ''a, xs : (''a * 'b) list) : 'b option =
    case xs of
        [] => NONE
      | (k', v) :: xs' => if k = k' then SOME v else assoc (k, xs')



(* Problem 3: dot *)
(* 
   Type: json * string -> json option
   
   Takes a json j and a string f (field name).
   If j is an Object that has a field named f, return SOME v
   where v is the contents of that field.
   If j is not an Object or does not contain field f, return NONE.
   
   Example: dot (Object [("x", Num 5.0), ("y", True)], "x") = SOME (Num 5.0)
            dot (Object [("x", Num 5.0)], "y") = NONE
            dot (Array [], "x") = NONE
   
   Hint: Use the assoc function.
   Sample solution: 4 short lines.
*)
fun dot (j : json, f : string) : json option =
    case j of
        Object pairs => assoc (f, pairs)
      | _ => NONE



(* Problem 4: one_fields *)
(* 
   Type: json -> string list
   
   Takes a json. 
   If it is an Object, return a list of all its field names (not field contents).
   Otherwise return empty list [].
   
   REQUIRED: Use a tail-recursive, locally defined helper function.
   Note: Result may have strings in reverse order from how they appear in
   the object, and this is acceptable.
   
   Example: one_fields (Object [("a", Num 1.0), ("b", True)]) could be
            ["b", "a"] or ["a", "b"]
            one_fields (Array []) = []
   
   Sample solution: about 11 lines.
*)
fun one_fields (j : json) : string list =
    let
        fun extract_fields (pairs : (string * json) list, acc : string list) : string list =
            case pairs of
                [] => acc
              | (name, _) :: rest => extract_fields (rest, name :: acc)
    in
        case j of
            Object pairs => extract_fields (pairs, [])
          | _ => []
    end



(* Problem 5: no_repeats *)
(* 
   Type: string list -> bool
   
   Takes a string list.
   Returns true if and only if no string appears more than once in the input.
   
   IMPORTANT: Do NOT use any explicit recursion!
   Use helper functions: length (pre-defined in SML) and dedup (provided).
   
   Example: no_repeats ["a", "b", "c"] = true
            no_repeats ["a", "b", "a"] = false
   
   Hint: dedup removes duplicates, so if the deduplicated list has the same
   length as the original, there were no repeats.
   
   Sample solution: one line.
*)
fun no_repeats (xs : string list) : bool =
    List.length xs = List.length (dedup xs)



(* Problem 6: recursive_no_field_repeats *)
(* 
   Type: json -> bool
   
   Takes a json.
   Returns true if and only if no object anywhere "inside" (arbitrarily nested)
   the json argument has repeated field names.
   
   Note: The proper answer for a json value like False or Num 5.0 is true.
   Also note: It is not relevant that different objects may have field names
   in common; each object is checked individually.
   
   Example: recursive_no_field_repeats (Object [("x", Num 1.0), ("x", Num 2.0)]) = false
            recursive_no_field_repeats (Object [("x", Num 1.0), ("y", Num 2.0)]) = true
   
   Hint: Use some of your previous functions. Define two local helper functions:
   - one for processing elements of a JSON array
   - one for processing contents of a JSON object's fields
   By defining these locally, they can call recursive_no_field_repeats
   in addition to calling themselves recursively.
   
   Sample solution: 16 lines.
*)
fun recursive_no_field_repeats (j : json) : bool =
    let
        fun check_array_elements (js : json list) : bool =
            case js of
                [] => true
              | x :: xs => recursive_no_field_repeats x andalso check_array_elements xs
        
        fun check_object_fields (pairs : (string * json) list) : bool =
            case pairs of
                [] => true
              | (_, v) :: rest => recursive_no_field_repeats v andalso check_object_fields rest
    in
        case j of
            Object pairs => 
                no_repeats (one_fields (Object pairs)) andalso check_object_fields pairs
          | Array js => check_array_elements js
          | _ => true
    end



(* Problem 7: count_occurrences *)
(* 
   Type: string list * exn -> (string * int) list
   
   Takes a string list (must be sorted) and an exception.
   If the string list is sorted (using the strcmp ordering we provided),
   return a list where each string is paired with the number of times it occurs.
   The order in the output list does not matter.
   If the list is not sorted, raise the exception argument.
   
   REQUIRED: Make a single pass over the input using a tail-recursive helper.
   The helper function should take several arguments, including the "current"
   string and its "current" count.
   
   Example: count_occurrences (["a","a","b","c","c","c"], Fail "test")
            could return [("a",2), ("b",1), ("c",3)]
            count_occurrences (["b","a"], Fail "unsorted")
            raises Fail "unsorted"
   
   Sample solution: 14 lines.
*)
fun count_occurrences (xs : string list, ex : exn) : (string * int) list =
    let
        fun count_helper (xs : string list, current : string option, count : int, acc : (string * int) list) : (string * int) list =
            case xs of
                [] => 
                    (case current of
                        SOME s => (s, count) :: acc
                      | NONE => acc)
              | x :: xs' =>
                    (case current of
                        NONE => count_helper (xs', SOME x, 1, acc)
                      | SOME s =>
                            if s = x then
                                count_helper (xs', SOME s, count + 1, acc)
                            else if s < x then
                                count_helper (xs', SOME x, 1, (s, count) :: acc)
                            else
                                raise ex)
    in
        List.rev (count_helper (xs, NONE, 0, []))
    end



(* Problem 8: string_values_for_field *)
(* 
   Type: string * (json list) -> string list
   (Note: parentheses are optional; REPL won't print them)
   
   Takes a field name (string) and a json list.
   For any object in the json list that:
   - has a field equal to the string, AND
   - has contents that are a JSON string (e.g., String "hi")
   Put the contents string (e.g., "hi") in the output list.
   
   Order does not matter; output should have duplicates when appropriate.
   Assume no single object has repeated field names.
   
   Example: string_values_for_field ("name", 
              [Object [("name", String "Alice")],
               Object [("name", String "Bob")],
               Object [("age", Num 30.0)]])
            could return ["Alice", "Bob"]
   
   Hint: Use the dot function.
   Sample solution: 6 lines.
*)
fun string_values_for_field (f : string, js : json list) : string list =
    case js of
        [] => []
      | j :: js' =>
            let
                val rest = string_values_for_field (f, js')
            in
                case dot (j, f) of
                    SOME (String s) => s :: rest
                  | _ => rest
            end



(* Problem 9: filter_field_value *)
(* 
   Type: string * string * json list -> json list
   
   Takes a field name (string), a target value (string), and a json list.
   Returns a subset of the third argument (json list), containing exactly those
   elements of the input list that:
   - have a field with name equal to the first string argument, AND
   - that field's contents are a JSON string equal to the second string argument
   
   Example: filter_field_value ("type", "car",
              [Object [("type", String "car")],
               Object [("type", String "bike")],
               Object [("type", String "car")]])
            returns a list with the 1st and 3rd objects.
   
   Hint: Use the dot function.
   Sample solution: less than 10 lines.
*)
fun filter_field_value (f : string, v : string, js : json list) : json list =
    case js of
        [] => []
      | j :: js' =>
            let
                val rest = filter_field_value (f, v, js')
            in
                case dot (j, f) of
                    SOME (String s) => if s = v then j :: rest else rest
                  | _ => rest
            end



(* ---------------------------------------------------------------------- *)
(* DATA ANALYSIS BINDINGS (Problems 10-15) *)
(* 
   These problems analyze real Seattle Police Department crime data.
   Use 'large_incident_reports_list' from the provided data file.
   You should use either histogram_for_field or filter_field_value as
   appropriate. None of these problems require many lines of code.
*)

fun histogram_for_field (field : string, js : json list) : (string * int) list =
    count_occurrences (sort_strings (string_values_for_field (field, js)), Fail "dummy")

(* Problem 10: large_event_clearance_description_histogram *)
(* 
   Type: (string * int) list
   
   Bind a histogram (using histogram_for_field) of the objects in
   large_incident_reports_list based on the "event_clearance_description" field.
   This shows what types of events occurred (e.g., shoplifting, noise complaint).
*)
val large_event_clearance_description_histogram : (string * int) list = 
    histogram_for_field ("event_clearance_description", large_incident_reports_list)

(* Problem 11: large_hundred_block_location_histogram *)
(* 
   Type: (string * int) list
   
   Bind a histogram (using histogram_for_field) of the objects in
   large_incident_reports_list based on the "hundred_block_location" field.
   This shows where events occurred (e.g., "4500 BLOCK OF 15TH AVE NE").
*)
val large_hundred_block_location_histogram : (string * int) list = 
    histogram_for_field ("hundred_block_location", large_incident_reports_list)

(* Problem 12: forty_third_and_the_ave_reports *)
(* 
   Type: json list
   
   Bind a json list containing the elements of large_incident_reports_list
   whose "hundred_block_location" field contains the JSON string
   "43XX BLOCK OF UNIVERSITY WAY NE".
   
   This filters for events at 43rd and University Way ("The Ave").
*)
val forty_third_and_the_ave_reports : json list = 
    filter_field_value ("hundred_block_location", "43XX BLOCK OF UNIVERSITY WAY NE", large_incident_reports_list)

(* Problem 13: forty_third_and_the_ave_event_clearance_description_histogram *)
(* 
   Type: (string * int) list
   
   Bind a histogram based on the "event_clearance_description" field
   (like in problem 10), but considering only the objects whose
   "hundred_block_location" field contains "43XX BLOCK OF UNIVERSITY WAY NE"
   (as filtered in problem 12).
   
   This shows what types of events happened at 43rd and The Ave.
*)
val forty_third_and_the_ave_event_clearance_description_histogram : (string * int) list = 
    histogram_for_field ("event_clearance_description", forty_third_and_the_ave_reports)

(* Problem 14: nineteenth_and_forty_fifth_reports *)
(* 
   Type: json list
   
   Bind a json list containing the elements of large_incident_reports_list
   whose "hundred_block_location" field contains the JSON string
   "45XX BLOCK OF 19TH AVE NE".
   
   This filters for events at 45th and 19th Ave NE.
*)
val nineteenth_and_forty_fifth_reports : json list = 
    filter_field_value ("hundred_block_location", "45XX BLOCK OF 19TH AVE NE", large_incident_reports_list)

(* Problem 15: nineteenth_and_forty_fifth_event_clearance_description_histogram *)
(* 
   Type: (string * int) list
   
   Bind a histogram based on the "event_clearance_description" field
   (like in problem 10), but considering only the objects whose
   "hundred_block_location" field contains "45XX BLOCK OF 19TH AVE NE"
   (as filtered in problem 14).
   
   This shows what types of events happened at 45th and 19th.
*)
val nineteenth_and_forty_fifth_event_clearance_description_histogram : (string * int) list = 
    histogram_for_field ("event_clearance_description", nineteenth_and_forty_fifth_reports) 


(* ---------------------------------------------------------------------- *)
(* JSON PRINTING (Problems 16-19) *)
(* 
   These problems convert json values to their string representation,
   which is the key step in printing JSON values.
*)

(* Problem 16: concat_with *)
(* 
   Type: string * string list -> string
   
   Takes a separator string and a list of strings.
   Returns the string that consists of all the strings in the list
   concatenated together, separated by the separator.
   
   IMPORTANT: The separator should be only between elements,
   not at the beginning or end.
   
   Use ML's ^ operator for concatenation (e.g., "hello" ^ "world" = "helloworld").
   
   Example: concat_with (", ", ["a", "b", "c"]) = "a, b, c"
            concat_with ("-", ["hello", "world"]) = "hello-world"
            concat_with (",", ["x"]) = "x"
            concat_with (",", []) = ""
   
   Sample solution: 5 lines.
*)
fun concat_with (sep : string, ss : string list) : string =
    case ss of
        [] => ""
      | s :: [] => s
      | s :: ss' => s ^ sep ^ concat_with (sep, ss')



(* Problem 17: quote_string *)
(* 
   Type: string -> string
   
   Takes a string and returns a string that is the same except
   there is an additional " character at the beginning and end.
   
   Example: quote_string "hello" = "\"hello\""
            (The result is a 7-character string: ", h, e, l, l, o, ")
   
   Sample solution: 1 line.
*)
fun quote_string (s : string) : string =
    "\"" ^ s ^ "\""



(* Problem 18: real_to_string_for_json *)
(* 
   Type: real -> string
   
   Takes a real number and returns its string representation.
   
   Problem: In ML, negative numbers start with ~ (e.g., ~3.14),
   but JSON uses the more common - character (e.g., -3.14).
   
   Solution: Use the provided real_to_string and real_abs functions.
   If the number is negative, manually add the - prefix.
   
   Example: real_to_string_for_json 3.14 = "3.14"
            real_to_string_for_json (~2.5) = "-2.5"
   
   Hint: Check if r < 0.0, then convert absolute value and prepend "-".
   
   Sample solution: 1-2 lines.
*)
fun real_to_string_for_json (r : real) : string =
    if r < 0.0 then "-" ^ real_to_string (real_abs r)
    else real_to_string r



(* Problem 19: json_to_string *)
(* 
   Type: json -> string
   
   Converts a json value into its proper string encoding according to
   the JSON syntax described in the assignment introduction:
   - Num r -> convert using real_to_string_for_json
   - String s -> quote the string
   - False -> "false"
   - True -> "true"
   - Null -> "null"
   - Array [...] -> "[" + comma-separated elements + "]"
   - Object {...} -> "{" + comma-separated "field":value pairs + "}"
   
   Example: json_to_string (Num 3.14) = "3.14"
            json_to_string (String "hi") = "\"hi\""
            json_to_string (Array [Num 1.0, True]) = "[1.0, true]"
            json_to_string (Object [("x", Num 5.0)]) = "{\"x\": 5.0}"
   
   Hint: The three previous problems are helpful. Define local helper functions
   for processing arrays and objects. In both cases, create a string list
   that you then pass to concat_with.
   
   Sample solution: 25 lines.
*)
fun json_to_string (j : json) : string =
    let
        fun array_to_strings (js : json list) : string list =
            case js of
                [] => []
              | x :: xs => json_to_string x :: array_to_strings xs
        
        fun pair_to_string ((name, value) : string * json) : string =
            quote_string name ^ ": " ^ json_to_string value
        
        fun pairs_to_strings (pairs : (string * json) list) : string list =
            case pairs of
                [] => []
              | p :: ps => pair_to_string p :: pairs_to_strings ps
    in
        case j of
            Num r => real_to_string_for_json r
          | String s => quote_string s
          | False => "false"
          | True => "true"
          | Null => "null"
          | Array js => "[" ^ concat_with (", ", array_to_strings js) ^ "]"
          | Object pairs => "{" ^ concat_with (", ", pairs_to_strings pairs) ^ "}"
    end
