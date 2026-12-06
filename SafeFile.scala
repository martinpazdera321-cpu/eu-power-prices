package power

import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, StandardCopyOption, StandardOpenOption}
import scala.collection.concurrent.TrieMap

// Safe writes to the data and report files, in one place.
//
//   writeAtomic  the new content goes to a temp file first and is then swapped in, so a
//                crash halfway never leaves a broken file; the temp file is always removed.
//   locked       one writer at a time per folder. Saving is "read the file, merge the new
//                rows in, write it back". Without a lock, the daemon and a manual `collect`
//                running at the same moment could each read the old file, and the second
//                write would silently drop the first one's rows.
//                The lock works across programs (an OS file lock on <folder>/.lock) and
//                across threads of this program.
object SafeFile:

  private val monitors = TrieMap.empty[Path, Object]

  def locked[A](dir: Path)(body: => A): A =
    val key = dir.toAbsolutePath.normalize
    val monitor = monitors.getOrElseUpdate(key, new Object)
    monitor.synchronized {
      Files.createDirectories(key)
      val channel = FileChannel.open(key.resolve(".lock"), StandardOpenOption.CREATE, StandardOpenOption.WRITE)
      try
        val lock = channel.lock() // waits while another program holds it
        try body
        finally lock.release()
      finally channel.close()
    }

  def writeAtomic(target: Path, text: String): Unit =
    val dir = target.toAbsolutePath.getParent
    Files.createDirectories(dir)
    val tmp = Files.createTempFile(dir, target.getFileName.toString + "-", ".tmp")
    try
      Files.writeString(tmp, text, UTF_8)
      Files.move(tmp, target, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
    finally Files.deleteIfExists(tmp)

  // The file's text, or None if it doesn't exist yet
  def read(file: Path): Option[String] =
    Option.when(Files.exists(file))(Files.readString(file, UTF_8))
