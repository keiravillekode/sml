use "testlib.sml";
use "circular-buffer.sml";

infixr |>
fun x |> f = f x

val testsuite =
  describe "circular-buffer" [
    test "reading empty buffer should fail"
      (fn _ => let
        val buf = CircularBuffer.create 1
      in
        (fn _ => CircularBuffer.read buf) |> Expect.error CircularBuffer.BufferEmpty
      end),

    test "can read an item just written"
      (fn _ => let
        val buf = CircularBuffer.create 1
      in
        CircularBuffer.write buf 1;
        CircularBuffer.read buf |> Expect.equalTo 1
      end),

    test "each item may only be read once"
      (fn _ => let
        val buf = CircularBuffer.create 1
      in
        CircularBuffer.write buf 1;
        CircularBuffer.read buf |> Expect.equalTo 1;
        (fn _ => CircularBuffer.read buf) |> Expect.error CircularBuffer.BufferEmpty
      end),

    test "items are read in the order they are written"
      (fn _ => let
        val buf = CircularBuffer.create 2
      in
        CircularBuffer.write buf 1;
        CircularBuffer.write buf 2;
        CircularBuffer.read buf |> Expect.equalTo 1;
        CircularBuffer.read buf |> Expect.equalTo 2
      end),

    test "full buffer can't be written to"
      (fn _ => let
        val buf = CircularBuffer.create 1
      in
        CircularBuffer.write buf 1;
        (fn _ => CircularBuffer.write buf 2) |> Expect.error CircularBuffer.BufferFull
      end),

    test "a read frees up capacity for another write"
      (fn _ => let
        val buf = CircularBuffer.create 1
      in
        CircularBuffer.write buf 1;
        CircularBuffer.read buf |> Expect.equalTo 1;
        CircularBuffer.write buf 2;
        CircularBuffer.read buf |> Expect.equalTo 2
      end),

    test "read position is maintained even across multiple writes"
      (fn _ => let
        val buf = CircularBuffer.create 3
      in
        CircularBuffer.write buf 1;
        CircularBuffer.write buf 2;
        CircularBuffer.read buf |> Expect.equalTo 1;
        CircularBuffer.write buf 3;
        CircularBuffer.read buf |> Expect.equalTo 2;
        CircularBuffer.read buf |> Expect.equalTo 3
      end),

    test "items cleared out of buffer can't be read"
      (fn _ => let
        val buf = CircularBuffer.create 1
      in
        CircularBuffer.write buf 1;
        CircularBuffer.clear buf;
        (fn _ => CircularBuffer.read buf) |> Expect.error CircularBuffer.BufferEmpty
      end),

    test "clear frees up capacity for another write"
      (fn _ => let
        val buf = CircularBuffer.create 1
      in
        CircularBuffer.write buf 1;
        CircularBuffer.clear buf;
        CircularBuffer.write buf 2;
        CircularBuffer.read buf |> Expect.equalTo 2
      end),

    test "clear does nothing on empty buffer"
      (fn _ => let
        val buf = CircularBuffer.create 1
      in
        CircularBuffer.clear buf;
        CircularBuffer.write buf 1;
        CircularBuffer.read buf |> Expect.equalTo 1
      end),

    test "overwrite acts like write on non-full buffer"
      (fn _ => let
        val buf = CircularBuffer.create 2
      in
        CircularBuffer.write buf 1;
        CircularBuffer.overwrite buf 2;
        CircularBuffer.read buf |> Expect.equalTo 1;
        CircularBuffer.read buf |> Expect.equalTo 2
      end),

    test "overwrite replaces the oldest item on full buffer"
      (fn _ => let
        val buf = CircularBuffer.create 2
      in
        CircularBuffer.write buf 1;
        CircularBuffer.write buf 2;
        CircularBuffer.overwrite buf 3;
        CircularBuffer.read buf |> Expect.equalTo 2;
        CircularBuffer.read buf |> Expect.equalTo 3
      end),

    test "overwrite replaces the oldest item remaining in buffer following a read"
      (fn _ => let
        val buf = CircularBuffer.create 3
      in
        CircularBuffer.write buf 1;
        CircularBuffer.write buf 2;
        CircularBuffer.write buf 3;
        CircularBuffer.read buf |> Expect.equalTo 1;
        CircularBuffer.write buf 4;
        CircularBuffer.overwrite buf 5;
        CircularBuffer.read buf |> Expect.equalTo 3;
        CircularBuffer.read buf |> Expect.equalTo 4;
        CircularBuffer.read buf |> Expect.equalTo 5
      end),

    test "initial clear does not affect wrapping around"
      (fn _ => let
        val buf = CircularBuffer.create 2
      in
        CircularBuffer.clear buf;
        CircularBuffer.write buf 1;
        CircularBuffer.write buf 2;
        CircularBuffer.overwrite buf 3;
        CircularBuffer.overwrite buf 4;
        CircularBuffer.read buf |> Expect.equalTo 3;
        CircularBuffer.read buf |> Expect.equalTo 4;
        (fn _ => CircularBuffer.read buf) |> Expect.error CircularBuffer.BufferEmpty
      end)
  ]

val _ = Test.run testsuite
