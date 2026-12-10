package hkmc2.io

import hkmc2.utils.*, shorthands.*
import collection.mutable.Map as MutMap
import scala.collection.immutable.ArraySeq
import java.nio.charset.StandardCharsets.UTF_8
import scala.scalajs.js, js.annotation.JSExport, js.JSConverters.*
import scala.scalajs.js.annotation.JSExportTopLevel
import scala.scalajs.js.typedarray.*

/**
 * In-memory file system for testing and web compiler. Stores files as a map
 * from normalized path strings to buffers, so repeated appends do not copy the whole file.
 *
 * JavaScript callers can `write` and `read` files as strings, `list` the stored paths, and `readBytes` a file as a
 * `Uint8Array`, which is how they obtain binary compiler outputs such as `.wasm` modules. `readBytes` returns a fresh
 * copy, so mutating it does not change the stored file. Reading a binary file with `read` decodes its bytes as UTF-8,
 * and `readBytes` of a file written as a string returns its UTF-8 encoding, as for files on disk. Both throw for a
 * missing path.
 */
class InMemoryFileSystem(initialFiles: Map[String, String]) extends FileSystem:
  private val files: MutMap[String, (Int, InMemoryFileSystem.Content)] = MutMap.from:
    initialFiles.map { case (k, v) => (Path(k).toString, (0, InMemoryFileSystem.Content.Text(new StringBuilder(v)))) }
  
  def read(path: Path): String = read(path.toString)
  
  def write(path: Path, content: String): Unit =
    write(path.toString, content)
  
  def readBytes(path: Path): ArraySeq[Byte] = stored(path.toString).asBytes
  
  def writeBytes(path: Path, content: ArraySeq[Byte]): Unit =
    update(path.toString, InMemoryFileSystem.Content.Bytes(content))
  
  def append(path: Path, content: String): Unit =
    files.updateWith(path.toString):
      case Some((ts, InMemoryFileSystem.Content.Text(buffer))) =>
        Some((ts + 1, InMemoryFileSystem.Content.Text(buffer.append(content))))
      case Some((ts, existing)) =>
        Some((ts + 1, InMemoryFileSystem.Content.Text(new StringBuilder(existing.asText).append(content))))
      case None => Some((0, InMemoryFileSystem.Content.Text(new StringBuilder(content))))
  
  def exists(path: Path): Bool = files.contains(path.toString)
  
  def getLastChangedTimestamp(path: Path): Long =
    files.get(path.toString) match
      case Some((ts, _)) => ts.toLong
      case None => throw new FileSystem.FileNotFoundException(path)
  
  @JSExport("write")
  def write(path: Str, content: Str): Unit =
    update(path, InMemoryFileSystem.Content.Text(new StringBuilder(content)))
  
  @JSExport("read")
  def read(path: Str): Str = stored(path).asText
  
  @JSExport("readBytes")
  def readBytes(path: Str): Uint8Array =
    val copy = stored(path).asBytes.toArray.toTypedArray
    new Uint8Array(copy.buffer, copy.byteOffset, copy.length)
  
  @JSExport("list")
  def list: js.Array[Str] = files.keys.toJSArray
  
  /** Get all files (for debugging) */
  def allFiles: Map[String, String] = files.view.mapValues(_._2.asText).toMap
  
  private def stored(path: Str): InMemoryFileSystem.Content =
    val normalizedPath = Path(path)
    files.getOrElse(normalizedPath.toString,
      throw new FileSystem.FileNotFoundException(normalizedPath))._2
  
  private def update(path: Str, content: InMemoryFileSystem.Content): Unit =
    files.updateWith(Path(path).toString):
      case Some((ts, _)) => Some((ts + 1, content))
      case None => Some((0, content))

object InMemoryFileSystem:
  /** Create an empty in-memory file system. */
  @JSExportTopLevel("InMemoryFileSystem")
  def apply(files: js.Array[js.Tuple2[Str, Str]]): InMemoryFileSystem =
    new InMemoryFileSystem(files.map(t => t._1 -> t._2).toMap)
  
  /** The content of a stored file, in the form it was last written in. */
  private enum Content:
    case Text(buffer: StringBuilder)
    case Bytes(bytes: ArraySeq[Byte])
    
    def asText: Str = this match
      case Text(buffer) => buffer.result()
      case Bytes(bytes) => new String(bytes.toArray, UTF_8)
    
    def asBytes: ArraySeq[Byte] = this match
      case Text(buffer) => ArraySeq.unsafeWrapArray(buffer.result().getBytes(UTF_8))
      case Bytes(bytes) => bytes
