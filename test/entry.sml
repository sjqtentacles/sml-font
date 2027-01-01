(* entry.sml -- runs every suite and exits with a status code. *)

fun runAllSuites () =
  ( Harness.reset ()
  ; ParseTests.run ()
  ; GlyphTests.run ()
  ; MeasureTests.run ()
  ; DrawTests.run ()
  ; MetricsTests.run ()
  ; CodePointTests.run ()
  ; PropsTests.run ()
  ; ComposeTests.run ()
  ; MoreTests.run ()
  ; Harness.run () )

fun main () =
  OS.Process.exit
    (if runAllSuites () then OS.Process.success else OS.Process.failure)
