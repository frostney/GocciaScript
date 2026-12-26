{ The empty prelude snapshot: an engine compiled with it compiles its preludes each time it is created. A build that
  makes a snapshot for a program (Goccia.Snapshot) puts that one ahead of this on the include path. }
const
  GocciaPreludeSnapshotSize = 0;
  GocciaPreludeSnapshot: array[0..0] of Byte = (0);
