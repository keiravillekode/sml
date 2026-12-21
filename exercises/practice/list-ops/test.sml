use "testlib.sml";
use "list-ops.sml";

infixr |>
fun x |> f = f x

val testsuite =
  describe "list-ops" [
    describe "append entries to a list and return the new list" [
      test "empty lists"
        (fn _ => append ([], []) |> Expect.equalTo []),

      test "list to empty list"
        (fn _ => append ([], [1, 2, 3, 4]) |> Expect.equalTo [1, 2, 3, 4]),

      test "empty list to list"
        (fn _ => append ([1, 2, 3, 4], []) |> Expect.equalTo [1, 2, 3, 4]),

      test "non-empty lists"
        (fn _ => append ([1, 2], [2, 3, 4, 5]) |> Expect.equalTo [1, 2, 2, 3, 4, 5])
    ],

    describe "concatenate a list of lists" [
      test "empty list"
        (fn _ => concat [] |> Expect.equalTo []),

      test "list of lists"
        (fn _ => concat [[1, 2], [3], [], [4, 5, 6]] |> Expect.equalTo [1, 2, 3, 4, 5, 6])
    ],

    describe "filter list returning only values that satisfy the filter function" [
      test "empty list"
        (fn _ => filter (fn x => x mod 2 = 1, []) |> Expect.equalTo []),

      test "non-empty list"
        (fn _ => filter (fn x => x mod 2 = 1, [1, 2, 3, 5]) |> Expect.equalTo [1, 3, 5])
    ],

    describe "returns the length of a list" [
      test "empty list"
        (fn _ => length [] |> Expect.equalTo 0),

      test "non-empty list"
        (fn _ => length [1, 2, 3, 4] |> Expect.equalTo 4)
    ],

    describe "return a list of elements whose values equal the list value transformed by the mapping function" [
      test "empty list"
        (fn _ => map (fn x => x + 1, []) |> Expect.equalTo []),

      test "non-empty list"
        (fn _ => map (fn x => x + 1, [1, 3, 5, 7]) |> Expect.equalTo [2, 4, 6, 8])
    ],

    describe "folds (reduces) the given list from the left with a function" [
      test "direction dependent function applied to non-empty list"
        (fn _ => foldl (fn (x, y) => x div y, 5, [2, 5]) |> Expect.equalTo 0),

      test "empty list"
        (fn _ => foldl (fn (acc, el) => el * acc, 2, []) |> Expect.equalTo 2),

      test "direction independent function applied to non-empty list"
        (fn _ => foldl (fn (acc, el) => el + acc, 5, [1, 2, 3, 4]) |> Expect.equalTo 15)
    ],

    describe "folds (reduces) the given list from the right with a function" [
      test "direction dependent function applied to non-empty list"
        (fn _ => foldr (fn (x, y) => x div y, 5, [2, 5]) |> Expect.equalTo 2),

      test "empty list"
        (fn _ => foldr (fn (acc, el) => el * acc, 2, []) |> Expect.equalTo 2),

      test "direction independent function applied to non-empty list"
        (fn _ => foldr (fn (acc, el) => el + acc, 5, [1, 2, 3, 4]) |> Expect.equalTo 15)
    ],

    describe "reverse the elements of the list" [
      test "empty list"
        (fn _ => reverse [] |> Expect.equalTo []),

      test "non-empty even-length list"
        (fn _ => reverse [1, 3, 5, 7] |> Expect.equalTo [7, 5, 3, 1]),

      test "non-empty odd-length list"
        (fn _ => reverse [1, 3, 5, 7, 9, 11, 13] |> Expect.equalTo [13, 11, 9, 7, 5, 3, 1])
    ]
  ]

val _ = Test.run testsuite
