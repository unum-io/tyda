package com.choreograph.tyda.iterator
import java.io.IOException
import java.util.UUID

import scala.util.Using

import com.github.plokhotnyuk.jsoniter_scala.core.ReaderConfig
import com.github.plokhotnyuk.jsoniter_scala.core.readFromArray
import com.github.plokhotnyuk.jsoniter_scala.core.writeToStream
import org.apache.hadoop.conf.Configuration
import org.apache.hadoop.fs.FileSystem
import org.apache.hadoop.fs.Path
import org.apache.hadoop.io.Text
import org.apache.hadoop.util.LineReader
import org.apache.parquet.hadoop.ParquetReader
import shapeless3.deriving.K0

import com.choreograph.tyda.Aggregator
import com.choreograph.tyda.Codec
import com.choreograph.tyda.CompiledExplodeExpr
import com.choreograph.tyda.CompiledExplodeExpr.Extracted
import com.choreograph.tyda.CompiledExpr
import com.choreograph.tyda.Dataset
import com.choreograph.tyda.Date
import com.choreograph.tyda.Decimal
import com.choreograph.tyda.Duration
import com.choreograph.tyda.Format
import com.choreograph.tyda.HivePartitionParser
import com.choreograph.tyda.Ord
import com.choreograph.tyda.Timestamp
import com.choreograph.tyda.iterator.AggregateExprEvaluation.aggregator
import com.choreograph.tyda.iterator.ExprEvaluation.lambda
import com.choreograph.tyda.json.CodecToJsoniter
import com.choreograph.tyda.parquet.CodecParquetWriter
import com.choreograph.tyda.parquet.CodecReadSupport
import com.choreograph.tyda.shapeless3extras.tupleInstances
import com.choreograph.tyda.unreachable

object DatasetOnIterator {
  def perform[T](ds: Dataset.Action): Unit =
    ds match {
      case Dataset.Action.Write(input, path, Format.Parquet) => writeParquetToPath(input, path, input.codec)
      case Dataset.Action.Write(input, path, Format.Json) => writeJsonToPath(input, path, input.codec)
      case Dataset.Action.WriteTable(_, _, _) =>
        throw new UnsupportedOperationException("WriteTable is not supported by IteratorRunner")
    }

  def apply[T](ds: Dataset[T]): Iterator[T] =
    ds match {
      case Dataset.ReadPath(path, format, false, filenameGlobFilter, codec) =>
        readFromPath(path, filenameGlobFilter, format)(using codec)
      case Dataset.ReadPathWithHivePartitions(
            basePath,
            path,
            format,
            filenameGlobFilter,
            partitionCodec,
            modelCodec
          ) =>
        readWithHivePartitions(basePath, path, filenameGlobFilter, format)(using partitionCodec, modelCodec)
      case Dataset.ReadPartitionsPaths(path, codec) =>
        val hadoopPath = new Path(path)
        val conf = new Configuration()
        val fs = hadoopPath.getFileSystem(conf)
        val partitions = Option(fs.globStatus(hadoopPath))
          .iterator
          .flatten
          .filter(_.isDirectory)
          .map(_.getPath.toString)
        val parser = HivePartitionParser.makeParser(using codec)
        partitions.map(parser)
      case _: (Dataset.Read[?] | Dataset.ReadWithMetadata[?] | Dataset.ReadTablePartitionsPaths[?]) =>
        throw new NotImplementedError(
          "DatasetOnIterator currently only has limited support for read operations. Only Parquet format is partly supported."
        )
      case Dataset.FromSeq(values, _) => values.iterator
      case Dataset.Filter(input, p) => apply(input).filter(lambda(p))
      case Dataset.Select(input, compiled) => select(apply(input), compiled)
      case Dataset.MapPartitions(input, f, _) => f(apply(input))
      case Dataset.Distinct(input) => apply(input).distinct
      case Dataset.Join(left, right, p) => JoinSelection.join(apply(left), apply(right), p)
      case Dataset.LeftOuterJoin(left, right, p) => JoinSelection.leftOuterJoin(apply(left), apply(right), p)
      case Dataset.FullOuterJoin(left, right, p) => JoinSelection.fullOuterJoin(apply(left), apply(right), p)
      case Dataset.LeftAntiJoin(left, right, p) => JoinSelection.leftAntiJoin(apply(left), apply(right), p)
      case Dataset.Aggregate(input, aggregateExpr) =>
        Iterator.single(aggregate(apply(input), aggregator(aggregateExpr)))
      case Dataset.GroupedAggregate(input, keyExpr, aggregateExpr) =>
        groupedAggregate(apply(input), lambda(keyExpr), aggregator(aggregateExpr))
      case Dataset.Union(left, right) => apply(left) ++ apply(right)
      case Dataset.Cache(input) => apply(input).iterator
      case Dataset.Limit(input, n) => apply(input).take(n)
      case Dataset.OrderBy(input, key: CompiledExpr[?, k]) =>
        given Ordering[k] = ordFromCodec(key.codec)
        apply(input).to(Vector).sortBy(lambda(key)).iterator
    }

  private def select[T, R](input: Iterator[T], compiled: CompiledExplodeExpr[T, R]): Iterator[R] =
    compiled.extractExplodes match {
      case Extracted.NoExplodes(expr) => input.map(lambda(expr))
      case Extracted.Explodes(explodes, compiled, _) =>
        val lambdas =
          tupleInstances(explodes).mapK[[s] =>> T => Vector[s]]([t] => lambda(_).andThen(_.toVector))
        input
          .flatMap(row => lambdas.constructCartesianProduct([t] => _(row)).map((row *: _)))
          .map(lambda(compiled))

    }

  extension [F[_], T](instances: K0.ProductInstances[F, T]) {
    private def constructCartesianProduct(f: [t] => F[t] => Vector[t]): Vector[T] = {
      val pure = [A] => (a: A) => Vector(a)
      val map = [A, B] => (a: Vector[A], f: A => B) => a.map(f)
      val ap = [A, B] => (fs: Vector[A => B], xs: Vector[A]) => fs.flatMap(xs.map)
      instances.constructA(f)(pure, map, ap)
    }
  }

  private def groupedAggregate[T, K, I, R](
      input: Iterator[T],
      key: T => K,
      agg: Aggregator[T, I, R]
  ): Iterator[(K, R)] =
    input.toSeq.groupMapReduce(key)(agg.reduce(agg.zero, _))(agg.merge).view.mapValues(agg.finish).iterator

  private def aggregate[T, R](input: Iterator[T], agg: Aggregator[T, ?, R]): Option[R] =
    input.map(agg.reduce(agg.zero, _)).reduceOption(agg.merge).map(agg.finish)

  /** Files matching `filenameGlobFilter` in `path`, except hidden files such as
    * [[Dataset.SuccessMarker]] and checksum files, like Spark does.
    */
  private def filesMatching(path: String, filenameGlobFilter: String): Iterator[Path] = {
    val conf = new Configuration()
    val hadoopPath = new Path(path, filenameGlobFilter)
    val fs = hadoopPath.getFileSystem(conf)
    fs.globStatus(hadoopPath).iterator.filter(_.isFile).map(_.getPath).filterNot(isHidden)
  }

  private def isHidden(path: Path): Boolean = path.getName.startsWith("_") || path.getName.startsWith(".")

  private def readFromPath[T: Codec](path: String, filenameGlobFilter: String, format: Format): Iterator[T] =
    filesMatching(path, filenameGlobFilter).flatMap(fileReader(format))

  private def readParquetFile[T: Codec](filePath: Path): Iterator[T] = {
    val reader = ParquetReader.builder(CodecReadSupport[T](), filePath).build()
    Iterator.continually(reader.read()).takeWhile(_ != null)
  }

  private def readJsonFile[T: Codec](filePath: Path): Iterator[T] = {
    val jsonCodec = CodecToJsoniter.create[T]
    val jsonConfig = ReaderConfig.withCheckForEndOfInput(false)
    val hadoopConfig = new Configuration()
    val fs = filePath.getFileSystem(hadoopConfig)
    val inputStream = fs.open(filePath)
    val reader = LineReader(inputStream)
    val text = new Text()
    Iterator
      .continually(reader.readLine(text))
      .takeWhile(_ > 0)
      .map(_ => readFromArray(text.getBytes, jsonConfig)(using jsonCodec))
  }

  private def fileReader[T: Codec](format: Format): Path => Iterator[T] =
    format match {
      case Format.Parquet => readParquetFile(_)
      case Format.Json => readJsonFile(_)
    }

  private def readWithHivePartitions[P: Codec, M: Codec](
      basePath: String,
      path: String,
      filenameGlobFilter: String,
      format: Format
  ): Iterator[(P, M)] =
    val decoder = partionParser[P](basePath)
    val readFile = fileReader[M](format)
    filesMatching(path, filenameGlobFilter).flatMap { filePath =>
      val partition = decoder(filePath)
      readFile(filePath).map(model => (partition, model))
    }

  private def partionParser[P: Codec](basePath: String): Path => P = {
    val parser = HivePartitionParser.makeParser[P]
    path => parser(path.toString.stripPrefix(basePath))
  }

  private def writeParquetToPath[T](input: Dataset[T], path: String, codec: Codec[T]): Unit = {
    given Codec[T] = codec
    writeCompleted(path, "data.parquet") { (_, filePath) =>
      Using.resource(CodecParquetWriter[T](filePath))(writer => apply(input).foreach(writer.write))
    }
  }

  private def writeJsonToPath[T](input: Dataset[T], path: String, codec: Codec[T]): Unit =
    writeCompleted(path, "data.json") { (fs, filePath) =>
      Using.resource(fs.create(filePath, false)) { outputStream =>
        val jsonCodec = CodecToJsoniter.create(using codec)
        apply(input).foreach { value =>
          writeToStream(value, outputStream)(using jsonCodec)
          outputStream.write('\n')
        }
      }
    }

  /** The temporary directory of an output path. Holding it locks the output
    * path for writing, and releasing it removes the directory. It can only be
    * obtained through [[TemporaryDirectory.claim]], so a writer never removes
    * the temporary directory of another writer.
    */
  private final class TemporaryDirectory private (val fs: FileSystem, val path: Path)

  private object TemporaryDirectory {

    /** Fails if `outputPath` already exists or is being written to. */
    def claim(fs: FileSystem, outputPath: Path): TemporaryDirectory = {
      def alreadyExists =
        new RuntimeException(
          s"Output path $outputPath already exists. Please remove it before writing or choose a different path."
        )
      if fs.exists(outputPath) then throw alreadyExists
      val path = new Path(outputPath, "_temporary")
      fs.create(new Path(path, "_lock"), false).close()
      if fs.listStatus(outputPath).exists(_.getPath.getName != path.getName) then
        fs.delete(path, true)
        throw alreadyExists
      new TemporaryDirectory(fs, path)
    }
  }

  private given Using.Releasable[TemporaryDirectory] = dir => dir.fs.delete(dir.path, true): Unit

  /** Writes `fileName` into `path` such that the file only appears once it is
    * complete, followed by a [[Dataset.SuccessMarker]].
    *
    * The file is written into a temporary directory and renamed into place.
    * Readers ignore the temporary directory since its name starts with `_`.
    * Writing to an existing path fails, similar to Spark's behavior when
    * writing to a path. The temporary directory is held until the success
    * marker is written, so that concurrent writers cannot overwrite each
    * other's output.
    */
  private def writeCompleted(path: String, fileName: String)(write: (FileSystem, Path) => Unit): Unit = {
    val outputPath = new Path(path)
    val fs = outputPath.getFileSystem(new Configuration())
    Using.resource(TemporaryDirectory.claim(fs, outputPath)) { temporary =>
      val temporaryFile = new Path(temporary.path, s"${UUID.randomUUID()}/$fileName")
      write(fs, temporaryFile)
      if !fs.rename(temporaryFile, new Path(outputPath, fileName)) then
        throw new IOException(s"Failed to move $temporaryFile to $outputPath")
      fs.create(new Path(outputPath, Dataset.SuccessMarker), false).close()
    }
  }

  private def ordFromCodec[T](codec: Codec[T]): Ord[T] =
    codec match {
      case Codec.Boolean => Ord[Boolean]
      case Codec.Byte => Ord[Byte]
      case Codec.Short => Ord[Short]
      case Codec.Int => Ord[Int]
      case Codec.Long => Ord[Long]
      case Codec.Float => Ord[Float]
      case Codec.Double => Ord[Double]
      case Codec.String => Ord[String]
      case _: Codec.Decimal[p, s] => Ord[Decimal[p, s]]
      case Codec.Date => Ord.fromOrdering(using Ordering[Date])
      case Codec.TimestampMicros => Ord.fromOrdering(using Ordering[Timestamp])
      case Codec.DurationMicros => Ord.fromOrdering(using Ordering[Duration])
      case Codec.Option(element: Codec[e]) =>
        given Ord[e] = ordFromCodec(element)
        Ord.sum[Option[e]]
      case Codec.Product(_, fields, _) => Ord.product(using fields.mapK([t] => f => ordFromCodec(f.codec)))
      case Codec.FromInjection(inj, to) =>
        val ordering = Ordering.by(inj(_))(using ordFromCodec(to))
        Ord.fromOrdering(using ordering)
      case Codec.Seq(_) | Codec.Map(_, _) | Codec.Bytes => unreachable("Collections are not orderable")
    }
}
