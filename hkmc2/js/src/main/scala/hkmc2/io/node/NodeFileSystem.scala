package hkmc2
package io
package node

import scala.collection.immutable.ArraySeq
import scala.scalajs.js
import scala.scalajs.js.annotation._
import scala.scalajs.js.typedarray.*

import hkmc2.utils.*, shorthands.*

/**
 * JavaScript implementation of [[FileSystem]] using Node.js fs module.
 */
private[io] class NodeFileSystem extends FileSystem:
  def read(path: Path): String =
    fs.readFileSync(path.toString, "utf8")
  
  def write(path: Path, content: String): Unit =
    fs.writeFileSync(path.toString, content)
  
  def readBytes(path: Path): ArraySeq[Byte] =
    val buffer = fs.readFileSync(path.toString)
    // A `Buffer` may be a view into a larger pooled `ArrayBuffer`, so the view must keep its offset and length.
    ArraySeq.unsafeWrapArray(new Int8Array(buffer.buffer, buffer.byteOffset, buffer.length).toArray)
  
  def writeBytes(path: Path, content: ArraySeq[Byte]): Unit =
    fs.writeFileSync(path.toString, content.toArray.toTypedArray)
  
  def append(path: Path, content: String): Unit =
    fs.appendFileSync(path.toString, content)
  
  def exists(path: Path): Bool =
    fs.existsSync(path.toString)
  
  def getLastChangedTimestamp(path: Path): Long =
    fs.lstatSync(path.toString).mtime.getTime().toLong
