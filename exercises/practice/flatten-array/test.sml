use "testlib.sml";
use "flatten-array.sml";

infixr |>
fun x |> f = f x

val testsuite =
  describe "flatten-array" [
    test "empty"
      (fn _ => flatten (List []) |> Expect.equalTo []),

    test "no nesting"
      (fn _ => flatten (List [Elem 0, Elem 1, Elem 2]) |> Expect.equalTo [0, 1, 2]),

    test "flattens a nested array"
      (fn _ => flatten (List [List [List []]]) |> Expect.equalTo []),

    test "flattens array with just integers present"
      (fn _ => flatten (List [Elem 1, List [Elem 2, Elem 3, Elem 4, Elem 5, Elem 6, Elem 7], Elem 8]) |> Expect.equalTo [1, 2, 3, 4, 5, 6, 7, 8]),

    test "5 level nesting"
      (fn _ => flatten (List [Elem 0, Elem 2, List [List [Elem 2, Elem 3], Elem 8, Elem 100, Elem 4, List [List [List [Elem 50]]]], Elem ~2]) |> Expect.equalTo [0, 2, 2, 3, 8, 100, 4, 50, ~2]),

    test "5 level nesting with multiple nested arrays"
      (fn _ => flatten (List [Elem 1, List [Elem 2, List [List [Elem 3]], List [Elem 4, List [List [Elem 5]]], Elem 6, Elem 7], Elem 8]) |> Expect.equalTo [1, 2, 3, 4, 5, 6, 7, 8]),

    test "null values are omitted from the final result"
      (fn _ => flatten (List [Elem 1, Elem 2, Empty]) |> Expect.equalTo [1, 2]),

    test "consecutive null values at the front of the array are omitted from the final result"
      (fn _ => flatten (List [Empty, Empty, Elem 3]) |> Expect.equalTo [3]),

    test "consecutive null values in the middle of the array are omitted from the final result"
      (fn _ => flatten (List [Elem 1, Empty, Empty, Elem 4]) |> Expect.equalTo [1, 4]),

    test "4 level nested array with null values"
      (fn _ => flatten (List [Elem 0, Elem 2, List [List [Elem 2, Elem 3], Elem 8, List [List [Elem 100]], Empty, List [List [Empty]]], Elem ~2]) |> Expect.equalTo [0, 2, 2, 3, 8, 100, ~2]),

    test "all values in nested array are null"
      (fn _ => flatten (List [Empty, List [List [List [Empty]]], Empty, Empty, List [List [Empty, Empty], Empty], Empty]) |> Expect.equalTo [])
  ]

val _ = Test.run testsuite
