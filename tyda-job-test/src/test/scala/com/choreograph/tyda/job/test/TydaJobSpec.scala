package com.choreograph.tyda.job.test

import org.scalatest.funsuite.AnyFunSuite

import com.choreograph.tyda.Codec
import com.choreograph.tyda.Dataset
import com.choreograph.tyda.RunnerArgs
import com.choreograph.tyda.iterator.IteratorRunner
import com.choreograph.tyda.job.CheckpointArg
import com.choreograph.tyda.job.TydaJob
import com.choreograph.tyda.job.TydaJobArgs
import com.choreograph.tyda.job.TydaJobContext
import com.choreograph.tyda.job.TydaJobContext.Step
import com.choreograph.tyda.table.ArgsParser
import com.choreograph.tyda.table.Partitioner
import com.choreograph.tyda.table.Sink
import com.choreograph.tyda.table.Source

object TydaJobSpec {
  final case class Model(name: String)
  object Job extends TydaJob[Job.Args] {
    final case class Args(source: Source[Model, Partitioner.None], sink: Sink[Model, Partitioner.None])

    def run(args: Args)(using TydaJobContext): Unit = {
      args.source.read.filter(_.name == "a").write(args.sink, EmptyTuple)
    }
  }

  object CheckpointJob extends TydaJob[CheckpointJob.Args] {
    final case class Args(
        source: Source[String, Partitioner.None],
        checkpoint: CheckpointArg,
        sink: Sink[String, Partitioner.None]
    )

    def run(args: Args)(using TydaJobContext): Unit = {
      args
        .source
        .read
        .map(_ + ": before checkpoint")
        .checkpoint(args.checkpoint)
        .map(_.replaceAll("before", "after"))
        .write(args.sink, EmptyTuple)
    }
  }

  object CheckpointReuseJob extends TydaJob[CheckpointReuseJob.Args] {
    final case class Args(
        source: Source[String, Partitioner.None],
        checkpoint: CheckpointArg,
        sink1: Sink[String, Partitioner.None],
        sink2: Sink[String, Partitioner.None]
    )

    def run(args: Args)(using TydaJobContext): Unit = {
      val cp = args.source.read.checkpoint(args.checkpoint)
      cp.write(args.sink1, EmptyTuple)
      cp.write(args.sink2, EmptyTuple)
    }
  }

  object CheckpointTwiceJob extends TydaJob[CheckpointTwiceJob.Args] {
    final case class Args(
        source: Source[String, Partitioner.None],
        checkpoint: CheckpointArg,
        sink: Sink[String, Partitioner.None]
    )

    def run(args: Args)(using TydaJobContext): Unit = {
      args
        .source
        .read
        .map(_ + ": before")
        .checkpoint(args.checkpoint)
        .map(_.replaceAll("before", "after"))
        .checkpoint(args.checkpoint)
        .map(_.replaceAll("after", "finally"))
        .write(args.sink, EmptyTuple)
    }
  }

  final case class PartitionValue(p: Int)
  object PartitionValue {
    extension [T: Codec](source: Source[T, Partitioner.Hive[PartitionValue]]) {
      def readWithPartitions(): Dataset[(PartitionValue, T)] = {
        val partitioner = Partitioner.Hive.fromSeqs[PartitionValue](Seq[Int]() *: EmptyTuple)
        source.asDataset(partitioner).withPartitionValues
      }
      def read(): Dataset[T] = readWithPartitions().select(_._2)
      def read(p: Int): Dataset[T] = {
        val partitioner = Partitioner.Hive.fromValue(PartitionValue(p))
        source.asDataset(partitioner).values
      }
    }
  }

  object JobPartitionedRead extends TydaJob[JobPartitionedRead.Args] {
    final case class Args(
        source: Source[Model, Partitioner.Hive[PartitionValue]],
        sink: Sink[Model, Partitioner.None]
    )

    def run(args: Args)(using TydaJobContext): Unit = {
      def read(p: Int): Dataset[Model] = args.source.read(p).map(v => v.copy(name = v.name + p.toString))

      read(1).union(read(2)).write(args.sink, EmptyTuple)
    }
  }

  object JobPartitionedReadUnfixed extends TydaJob[JobPartitionedReadUnfixed.Args] {
    final case class Args(
        source: Source[Model, Partitioner.Hive[PartitionValue]],
        sink: Sink[Model, Partitioner.None]
    )

    def run(args: Args)(using TydaJobContext): Unit = {
      args.source.readWithPartitions().map((p, v) => v.copy(name = v.name + p.p)).write(args.sink, EmptyTuple)
    }
  }

  object JobPartitionedWrite extends TydaJob[JobPartitionedWrite.Args] {
    final case class Args(
        source: Source[Model, Partitioner.None],
        sink: Sink[Model, Partitioner.Hive[PartitionValue]]
    )

    def run(args: Args)(using TydaJobContext): Unit = {
      def write(p: Int): Unit =
        args.source.read.map(v => v.copy(name = v.name + p.toString)).write(args.sink, PartitionValue(p))

      write(1)
      write(2)
    }
  }

  object StepsJob extends TydaJob[StepsJob.Args] {
    final case class Args(
        source: Source[Model, Partitioner.None],
        first: Sink[Model, Partitioner.None],
        firstRead: Source[Model, Partitioner.None],
        second: Sink[Model, Partitioner.None],
        secondRead: Source[Model, Partitioner.None],
        third: Sink[Model, Partitioner.None],
        independentOutput: Sink[Model, Partitioner.None]
    )

    def run(args: Args)(using TydaJobContext): Unit = {
      args.source.read.write(args.first, EmptyTuple)
      args.firstRead.read.filter(_.name == "a").write(args.second, EmptyTuple)
      args.firstRead.read.union(args.secondRead.read).write(args.third, EmptyTuple)
      args.source.read.write(args.independentOutput, EmptyTuple)
    }
  }

  object SubqueryStepsJob extends TydaJob[SubqueryStepsJob.Args] {
    final case class Args(
        source: Source[Model, Partitioner.None],
        first: Sink[Model, Partitioner.None],
        firstRead: Source[Model, Partitioner.None],
        second: Sink[Model, Partitioner.None]
    )

    def run(args: Args)(using TydaJobContext): Unit = {
      args.source.read.write(args.first, EmptyTuple)
      val firstIsEmpty = !args.firstRead.read.exists
      args.source.read.where(_ => firstIsEmpty).write(args.second, EmptyTuple)
    }
  }

  object CheckpointStepsJob extends TydaJob[CheckpointStepsJob.Args] {
    final case class Args(
        source: Source[String, Partitioner.None],
        checkpoint: CheckpointArg,
        sink1: Sink[String, Partitioner.None],
        sink2: Sink[String, Partitioner.None]
    )

    def run(args: Args)(using TydaJobContext): Unit = {
      val cp = args.source.read.checkpoint(args.checkpoint)
      cp.write(args.sink1, EmptyTuple)
      cp.write(args.sink2, EmptyTuple)
    }
  }
}

class TydaJobSpec extends AnyFunSuite {
  import TydaJobSpec.*

  test("basic") {
    var ranVerify = false
    testJob(Job.Args(
      Source.Test(Seq(Model("a"), Model("b"))),
      Sink.Test { data =>
        ranVerify = true
        val _ = assert(data == Seq(Model("a")))
      }
    ))
    assert(ranVerify)
  }

  test("checkpoint") {
    var ranVerify1 = false
    var ranVerify2 = false
    testJob(CheckpointJob.Args(
      Source.Test(Seq("a", "b")),
      CheckpointArg.Test { data =>
        ranVerify1 = true
        val _ = assert(data == Seq("a: before checkpoint", "b: before checkpoint"))
      },
      Sink.Test { data =>
        ranVerify2 = true
        val _ = assert(data == Seq("a: after checkpoint", "b: after checkpoint"))
      }
    ))
    assert(ranVerify1)
    assert(ranVerify2)
  }

  test("checkpoint twice") {
    var ranCheckpointVerify = 0
    testJob(CheckpointTwiceJob.Args(
      Source.Test(Seq("a", "b")),
      CheckpointArg.Test { _ => ranCheckpointVerify += 1 },
      Sink.Test { data => assert(data == Seq("a: finally", "b: finally")) }
    ))
    assert(ranCheckpointVerify == 2)
  }

  test("checkpoint reuse") {
    var ranCheckpointVerify = 0
    testJob(CheckpointReuseJob.Args(
      Source.Test(Seq("a", "b")),
      CheckpointArg.Test { _ => ranCheckpointVerify += 1 },
      Sink.Test { data => assert(data == Seq("a", "b")) },
      Sink.Test { data => assert(data == Seq("a", "b")) }
    ))
    assert(ranCheckpointVerify == 1)
  }

  test("support reading any partitions from a unfixed source") {
    testJob(JobPartitionedRead.Args(
      Source.Test(Seq(Model("a"), Model("b"))),
      Sink.Test { data => assert(data == Seq(Model("a1"), Model("b1"), Model("a2"), Model("b2"))) }
    ))
  }

  test("support reading from different partitions") {
    testJob(JobPartitionedRead.Args(
      Source.Test(PartitionValue(1) -> Seq(Model("a"), Model("b")), PartitionValue(2) -> Seq(Model("c"))),
      Sink.Test { data => assert(data == Seq(Model("a1"), Model("b1"), Model("c2"))) }
    ))
  }

  test("support unfixed reading from different partitions") {
    testJob(JobPartitionedReadUnfixed.Args(
      Source.Test(PartitionValue(1) -> Seq(Model("a"), Model("b")), PartitionValue(2) -> Seq(Model("c"))),
      Sink.Test { data => assert(data == Seq(Model("a1"), Model("b1"), Model("c2"))) }
    ))
  }

  test("support verifying different partitions independently") {
    testJob(JobPartitionedWrite.Args(
      Source.Test(Seq(Model("a"), Model("b"))),
      Sink.Test(
        PartitionValue(1) -> { data => assert(data == Seq(Model("a1"), Model("b1"))) },
        PartitionValue(2) -> { data => assert(data == Seq(Model("a2"), Model("b2"))) }
      )
    ))
  }

  test("throw on writing to a partition without a specified verify") {
    val e = intercept[RuntimeException] {
      testJob(JobPartitionedWrite.Args(
        Source.Test(Seq(Model("a"), Model("b"))),
        Sink.Test(
          PartitionValue(1) -> { data => assert(data == Seq(Model("a1"), Model("b1"))) },
          PartitionValue(3) -> { data => assert(data == Seq(Model("a2"), Model("b2"))) }
        )
      ))
    }
    assert(e.getMessage().contains("Missing verifier"))
  }

  test("support verifying different partitions using a single verify") {
    testJob(JobPartitionedWrite.Args(
      Source.Test(Seq(Model("a"), Model("b"))),
      Sink.Test { data => assert(data.map(_.name.head) == Seq('a', 'b')) }
    ))
  }

  test("throw when reading from unspecified partition") {
    val e = intercept[RuntimeException] {
      testJob(JobPartitionedRead.Args(
        Source.Test(PartitionValue(1) -> Seq(Model("a"), Model("b"))),
        Sink.Test(_ => ())
      ))
    }
    assert(e.getMessage().contains("does not match any of the specified partitions"))
  }

  test("split a job into steps based on the sinks the writes read from") {
    val steps = StepsJob.steps(StepsJob.Args(
      source = Source.Path("/data/first-input/"),
      first = Sink.Path("/data/first"),
      firstRead = Source.Path("/data/first/"),
      second = Sink.Path("/data/second/"),
      secondRead = Source.Path("/data/second/"),
      third = Sink.Path("/data/third/"),
      independentOutput = Sink.Path("/data/independent/")
    ))
    assert(
      steps == Seq(
        Step("first", Seq()),
        Step("second", Seq("first")),
        Step("third", Seq("first", "second")),
        Step("independent-output", Seq())
      )
    )
  }

  test("detect steps read in subqueries") {
    val steps = SubqueryStepsJob.steps(SubqueryStepsJob.Args(
      Source.Path("/data/source/"),
      Sink.Path("/data/first/"),
      Source.Path("/data/first/"),
      Sink.Path("/data/second/")
    ))
    assert(steps == Seq(Step("first", Seq()), Step("second", Seq("first"))))
  }

  test("checkpoints are part of the steps reading them") {
    val steps = CheckpointStepsJob.steps(CheckpointStepsJob.Args(
      Source.Path("/data/source/"),
      CheckpointArg.Path("/checkpoints"),
      Sink.Path("/data/sink1/"),
      Sink.Path("/data/sink2/")
    ))
    assert(steps == Seq(Step("sink1", Seq()), Step("sink2", Seq())))
  }

  test("run a single step") {
    var ran = Seq.empty[String]
    val args = StepsJob.Args(
      source = Source.Test(Seq(Model("a"))),
      first = Sink.Test(_ => ran :+= "first"),
      firstRead = Source.Test(Seq()),
      second = Sink.Test(_ => ran :+= "second"),
      secondRead = Source.Test(Seq()),
      third = Sink.Test(_ => ran :+= "third"),
      independentOutput = Sink.Test(_ => ran :+= "independent-output")
    )
    val context = TydaJobContext(IteratorRunner)
    StepsJob.run(args)(using context)
    context.run("independent-output", StepsJob.sourceSinkTraversal.namedSinks(args))
    assert(ran == Seq("independent-output"))
  }

  test("throw when running an unknown step") {
    val args = Job.Args(Source.Test(Seq()), Sink.Test(_ => ()))
    val context = TydaJobContext(IteratorRunner)
    Job.run(args)(using context)
    val e =
      intercept[IllegalArgumentException](context.run("unknown", Job.sourceSinkTraversal.namedSinks(args)))
    assert(e.getMessage.contains("available steps: sink"))
  }

  test("parse the step to run") {
    assert(
      ArgsParser.parse[TydaJobArgs](Seq("--runner", "iterator", "--step", "first")) ==
        Right(TydaJobArgs(RunnerArgs.Iterator, Some("first")))
    )
  }

  test("throw exception on verify failure") {
    assertThrows[AssertionError] {
      testJob(Job.Args(
        Source.Test(Seq(Model("b"))),
        Sink.Test { data => val _ = Predef.assert(data == Seq(Model("a"))) }
      ))
    }
  }
}
