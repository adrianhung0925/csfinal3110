open OUnit2

let pp_pair (a, b) = Printf.sprintf "(%g, %g)" a b
let pp_ipair (a, b) = Printf.sprintf "(%d, %d)" a b
let pp_cells cells = "[" ^ String.concat "; " (List.map pp_ipair cells) ^ "]"

let extents_test name shape expected =
  name >:: fun _ ->
  assert_equal expected (Shape.half_extents shape) ~printer:pp_pair

let hit_test name shape ~dx ~dy ~half expected =
  name >:: fun _ ->
  assert_equal expected
    (Shape.hits_square shape ~dx ~dy ~half)
    ~printer:string_of_bool

let circle5 = Shape.Circle { radius = 5. }
let rect40x10 = Shape.Rect { w = 40.; h = 10. }

(* "1" with cell 10 is 5 cells (50 units) wide and 7 cells (70 units) tall, so
   its top-left corner is at (-25, -35) from its center. *)
let one10 = Shape.Text { text = "1"; cell = 10. }

(** [first n xs] is the first [n] elements of [xs]. *)
let rec first n xs =
  match xs with
  | [] -> []
  | x :: rest -> if n = 0 then [] else x :: first (n - 1) rest

(* The Professor's "A1" attack with cells of side 12: 11 cells (132 units) wide
   and 7 cells (84 units) tall, so its top-left corner is at (-66, -42) from its
   center. A student's square has half-side 8. *)
let a1 = Shape.Text { text = "A1"; cell = 12. }

let a1_tests =
  [
    ( "the top row of A1, with the 1 starting 6 columns right" >:: fun _ ->
      (* The top of "A" is .###. (columns 1-3); the top of "1" is ..#.., which
         is column 2 of the second letter: 6 + 2 = 8. *)
      assert_equal
        [ (1, 0); (2, 0); (3, 0); (8, 0) ]
        (first 4 (Shape.text_cells "A1"))
        ~printer:pp_cells );
    (* Cell (8, 0) has its center at (8.5 * 12 - 66, 0.5 * 12 - 42) = (36, -36). *)
    hit_test "A1: a student on a lit cell is hit" a1 ~dx:36. ~dy:(-36.) ~half:8.
      true;
    (* The hole of the "A" is columns 1-3, rows 1-2: x from -54 to -18 and y from
       -30 to -6. A student centered at (-36, -18) spans -44 to -28 and -26 to
       -10, so it touches no lit cell. *)
    hit_test "A1: a student inside the hole of the A is not hit" a1 ~dx:(-36.)
      ~dy:(-18.) ~half:8. false;
    (* 100 is more than 66 + 8 to the right of the word. *)
    hit_test "A1: a student far to the right is not hit" a1 ~dx:100. ~dy:0.
      ~half:8. false;
  ]

let tests =
  "Shape"
  >::: [
         extents_test "circle extents" circle5 (5., 5.);
         extents_test "rect extents" rect40x10 (20., 5.);
         extents_test "text A1 extents"
           (Shape.Text { text = "A1"; cell = 12. })
           (66., 42.);
         ( "text_size" >:: fun _ ->
           assert_equal (11, 7) (Shape.text_size "A1") ~printer:pp_ipair;
           assert_equal (17, 7) (Shape.text_size "ABC") ~printer:pp_ipair;
           assert_equal (0, 7) (Shape.text_size "") ~printer:pp_ipair );
         ( "text_cells of 1, row by row" >:: fun _ ->
           assert_equal
             [
               (2, 0);
               (1, 1);
               (2, 1);
               (2, 2);
               (2, 3);
               (2, 4);
               (2, 5);
               (1, 6);
               (2, 6);
               (3, 6);
             ]
             (Shape.text_cells "1") ~printer:pp_cells );
         ( "second letter starts 6 columns right" >:: fun _ ->
           let cells = Shape.text_cells "11" in
           assert_equal 20 (List.length cells) ~printer:string_of_int;
           assert_bool "(8, 0) is lit" (List.mem (8, 0) cells) );
         ( "space, empty, and unknown characters have no cells" >:: fun _ ->
           assert_equal [] (Shape.text_cells "") ~printer:pp_cells;
           assert_equal [] (Shape.text_cells " ") ~printer:pp_cells;
           assert_equal [] (Shape.text_cells "?") ~printer:pp_cells );
         ( "lowercase is drawn as uppercase" >:: fun _ ->
           assert_equal (Shape.text_cells "A") (Shape.text_cells "a")
             ~printer:pp_cells );
         ( "every supported character has cells inside its glyph" >:: fun _ ->
           String.iter
             (fun ch ->
               let cells = Shape.text_cells (String.make 1 ch) in
               assert_bool (String.make 1 ch ^ " has cells") (cells <> []);
               List.iter
                 (fun (c, r) ->
                   assert_bool "inside 5x7" (c >= 0 && c < 5 && r >= 0 && r < 7))
                 cells)
             "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789" );
         (* Circle radius 5 vs a square of half-side 8. *)
         hit_test "circle: edges touch" circle5 ~dx:13. ~dy:0. ~half:8. true;
         hit_test "circle: just apart" circle5 ~dx:14. ~dy:0. ~half:8. false;
         (* At (11, 11) the closest corner is (3, 3): 18 <= 25. At (12, 12) it
            is (4, 4): 32 > 25. *)
         hit_test "circle: near a corner" circle5 ~dx:11. ~dy:11. ~half:8. true;
         hit_test "circle: past a corner" circle5 ~dx:12. ~dy:12. ~half:8. false;
         hit_test "circle inside the square" circle5 ~dx:0. ~dy:0. ~half:8. true;
         hit_test "circle bigger than the square"
           (Shape.Circle { radius = 50. })
           ~dx:20. ~dy:0. ~half:8. true;
         (* Rect 40x10: touching when |dx| = 20 + 8 or |dy| = 5 + 8. *)
         hit_test "rect: side touch" rect40x10 ~dx:28. ~dy:0. ~half:8. true;
         hit_test "rect: side apart" rect40x10 ~dx:28.5 ~dy:0. ~half:8. false;
         hit_test "rect: top touch" rect40x10 ~dx:0. ~dy:(-13.) ~half:8. true;
         hit_test "rect: top apart" rect40x10 ~dx:0. ~dy:(-13.5) ~half:8. false;
         (* Lit cell (2, 0) of "1" has its center at (25 - 25, 5 - 35) = (0,
            -30). Cell (0, 0) is empty; its center (-20, -30) is 10 units from
            the nearest lit cell, so a tiny square there is safe. *)
         hit_test "text: on a lit cell" one10 ~dx:0. ~dy:(-30.) ~half:1. true;
         hit_test "text: gap inside the bounding box is safe" one10 ~dx:(-20.)
           ~dy:(-30.) ~half:1. false;
         hit_test "text: far away" one10 ~dx:100. ~dy:0. ~half:8. false;
       ]
     @ a1_tests
