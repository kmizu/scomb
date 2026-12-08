package com.github.kmizu.scomb.python

import java.io.{BufferedInputStream, DataInputStream, IOException}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.collection.mutable.ArrayBuffer
import scala.io.Source
import scala.util.Using

/** Parses Python source to the AST defined by CPython 3.12. */
object Python312Parser {
  /** AST columns are zero-based UTF-8 byte offsets and line numbers start at one. */
  final case class Span(line: Option[Int], column: Option[Int], endLine: Option[Int], endColumn: Option[Int])

  enum Value {
    case Node(kind: String, fields: Vector[(String, Value)], span: Span)
    case ListValue(values: Vector[Value])
    case TupleValue(values: Vector[Value])
    case NoneValue, EllipsisValue
    case BooleanValue(value: Boolean)
    case IntegerValue(value: BigInt)
    case FloatValue(value: Double)
    case ComplexValue(real: Double, imaginary: Double)
    case BytesValue(value: Vector[Byte])
    case StringValue(value: String)
  }

  enum Mode(val argument: String) {
    case Module extends Mode("exec")
    case Expression extends Mode("eval")
    case Interactive extends Mode("single")
    case FunctionType extends Mode("func_type")
  }

  sealed trait ParseError { def message: String }
  /** These are CPython SyntaxError coordinates, whose offsets count characters from one. */
  final case class SyntaxError(message: String, span: Span) extends ParseError
  final case class BackendError(message: String) extends ParseError

  private lazy val backend = Using.resource(
    Source.fromResource("com/github/kmizu/scomb/python/parse_ast.py")(scala.io.Codec.UTF8)
  )(_.mkString)

  def parse(source: String, mode: Mode = Mode.Module, filename: String = "<string>",
            typeComments: Boolean = false, python: String = "python3.12"): Either[ParseError, Value.Node] =
    run(mode, filename, typeComments, python, encoded = false)(path => Files.writeString(path, source, UTF_8))

  /** Detect the source encoding from a BOM or coding declaration, as CPython does for files. */
  def parseBytes(source: Array[Byte], mode: Mode = Mode.Module, filename: String = "<string>",
                 typeComments: Boolean = false, python: String = "python3.12"): Either[ParseError, Value.Node] =
    run(mode, filename, typeComments, python, encoded = true)(path => Files.write(path, source))

  private def run(mode: Mode, filename: String, typeComments: Boolean, python: String, encoded: Boolean)
                 (writeInput: Path => Unit): Either[ParseError, Value.Node] = {
    try {
      // Separate files let the child read and write independently of pipe capacity.
      val directory = Files.createTempDirectory("scomb-python-")
      val input = directory.resolve("source")
      val output = directory.resolve("ast")
      val errors = directory.resolve("stderr")
      try {
        writeInput(input)
        val process = new ProcessBuilder(python, "-I", "-S", "-c", backend, mode.argument, filename,
          typeComments.toString, encoded.toString)
          .redirectInput(input.toFile)
          .redirectOutput(output.toFile)
          .redirectError(errors.toFile)
          .start()
        try {
          val status = process.waitFor()
          if (status == 0)
            Using.resource(new DataInputStream(new BufferedInputStream(Files.newInputStream(output))))(readResponse)
          else {
            val detail = Using.resource(Files.newInputStream(errors))(stream =>
              new String(stream.readNBytes(4096), UTF_8).trim)
            Left(BackendError(s"CPython exited with status $status" + (if (detail.isEmpty) "" else s"\n$detail")))
          }
        } catch {
          case error: InterruptedException =>
            process.destroyForcibly()
            throw error
        }
      } finally {
        Files.deleteIfExists(errors)
        Files.deleteIfExists(output)
        Files.deleteIfExists(input)
        Files.deleteIfExists(directory)
      }
    } catch {
      case error: IOException => Left(BackendError(error.toString))
      case _: InterruptedException =>
        Thread.currentThread().interrupt()
        Left(BackendError("Python parsing interrupted"))
    }
  }

  private def readString(input: DataInputStream): String = {
    val chars = Array.fill(input.readInt())(input.readChar())
    new String(chars)
  }

  private def readSpan(input: DataInputStream): Span = {
    def readPosition(): Option[Int] = Some(input.readInt()).filter(_ != -1)
    Span(readPosition(), readPosition(), readPosition(), readPosition())
  }

  private def readResponse(input: DataInputStream): Either[ParseError, Value.Node] = input.readUnsignedByte() match {
    case 0 => Right(readTree(input))
    case 1 => Left(SyntaxError(readString(input), readSpan(input)))
    case 2 => Left(BackendError(readString(input)))
    case tag => throw new IOException(s"Unknown Python parser response $tag")
  }

  private def readTree(input: DataInputStream): Value.Node = {
    import Value.*
    val values = ArrayBuffer.empty[Value]

    def take(count: Int): Vector[Value] = {
      if (count < 0 || count > values.size) throw new IOException("Invalid Python AST field count")
      val start = values.size - count
      val children = values.iterator.drop(start).toVector
      values.remove(start, count)
      children
    }

    var tag = input.readUnsignedByte()
    while (tag != 0) {
      val value = tag match {
        case 1 =>
          val kind = readString(input)
          val children = take(input.readInt())
          val fields = children.map(child => readString(input) -> child)
          Node(kind, fields, readSpan(input))
        case 2 => ListValue(take(input.readInt()))
        case 3 => TupleValue(take(input.readInt()))
        case 4 => NoneValue
        case 5 => EllipsisValue
        case 6 => BooleanValue(true)
        case 7 => BooleanValue(false)
        case 8 => IntegerValue(BigInt(readString(input), 16))
        case 9 => FloatValue(input.readDouble())
        case 10 => ComplexValue(input.readDouble(), input.readDouble())
        case 11 =>
          val bytes = new Array[Byte](input.readInt())
          input.readFully(bytes)
          BytesValue(bytes.toVector)
        case 12 => StringValue(readString(input))
        case _ => throw new IOException(s"Unknown Python AST value $tag")
      }
      values += value
      tag = input.readUnsignedByte()
    }
    values.toVector match {
      case Vector(root: Node) => root
      case _ => throw new IOException("Expected one Python AST root")
    }
  }
}
