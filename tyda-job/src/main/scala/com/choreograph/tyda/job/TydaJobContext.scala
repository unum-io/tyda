package com.choreograph.tyda.job

import java.util.UUID

import scala.collection.mutable

import com.choreograph.tyda.Dataset
import com.choreograph.tyda.Runner
import com.choreograph.tyda.RunnerArgs
import com.choreograph.tyda.table.NamedSink
import com.choreograph.tyda.table.Partitioner
import com.choreograph.tyda.table.Sink
import com.choreograph.tyda.table.Source

class TydaJobContext(private val runner: Runner) {
  import TydaJobContext.*

  def this(args: TydaJobArgs, name: String) = this(RunnerArgs.createRunner(args.runner, name))

  private val writes = mutable.Queue.empty[Write[?, ?]]

  private[tyda] def usedSinks: Seq[Sink[?, ?]] = writes.iterator.map(_.sink).toSeq

  def write[T, P <: Partitioner](ds: Dataset[T], sink: Sink[T, P], partitioner: P): Unit =
    writes.enqueue(Write(ds, sink, partitioner))

  private def toSinkSource[T](
      checkpoint: CheckpointArg,
      ds: Dataset[T]
  ): (Sink[T, Partitioner.None], Source[T, Partitioner.None]) =
    checkpoint match {
      case CheckpointArg.Test(verify) => (Sink.Test(verify), Source.Test(privateCollect(ds)))
      case CheckpointArg.Path(basePath) =>
        val uuid = UUID.randomUUID().toString
        (Sink.Path(s"$basePath/$uuid/"), Source.Path(s"$basePath/$uuid/"))
    }

  def checkpoint[T](ds: Dataset[T], checkpoint: CheckpointArg): Dataset[T] =
    val (sink, source) = toSinkSource(checkpoint, ds)
    writes.enqueue(Write(ds, sink, Partitioner.None))
    source.read(using ds.codec)

  @deprecated(
    "Should not be used and will be removed.\n" +
      "Jobs structure should not depend on data directly instead subqueries can be used in some cases."
  )
  def collect[T](ds: Dataset[T]): Seq[T] = runner.collect(ds)

  private def privateCollect[T](ds: Dataset[T]): Seq[T] = runner.collect(ds)

  def run(): Unit = writes.foreach(execute)

  /** Splits the job into steps, one per sink argument, that can be executed
    * independently.
    *
    * A step depends on another step when it reads from the location of a sink
    * written by that step earlier in the job. Writes to sinks that are not
    * arguments, like checkpoints, are executed as part of every step reading
    * from them.
    */
  private[tyda] def steps(namedSinks: Seq[NamedSink]): Seq[Step] = plan(namedSinks).map(_.step)

  /** Executes only the writes of a single step, see [[steps]]. */
  private[tyda] def run(step: String, namedSinks: Seq[NamedSink]): Unit = {
    val planned = plan(namedSinks)
    val available = planned.map(_.step.name).mkString(", ")
    planned
      .find(_.step.name == step)
      .getOrElse(throw new IllegalArgumentException(s"Unknown step '$step', available steps: $available"))
      .writes
      .foreach(execute)
  }

  private def plan(namedSinks: Seq[NamedSink]): Seq[PlannedStep] = {
    val queued = writes.toIndexedSeq
    val stepNames: Map[Sink[?, ?], String] = namedSinks.map(named => named.sink -> named.name).toMap
    val stepName = (index: Int) => stepNames.get(queued(index).sink)

    val upstream: IndexedSeq[Seq[Int]] = queued
      .zipWithIndex
      .map { (write, index) =>
        val reads = readLocations(write.ds)
        queued
          .take(index)
          .zipWithIndex
          .collect {
            case (earlier, earlierIndex)
                if sinkLocation(earlier.sink).exists(l => reads.exists(l.contains)) => earlierIndex
          }
      }

    // Writes only depend on earlier writes, so the inputs can be computed in queue order
    val inputs: IndexedSeq[Inputs] = upstream.foldLeft(IndexedSeq.empty[Inputs]) { (computed, dependencies) =>
      computed :+ dependencies.foldLeft(Inputs(Set.empty, Set.empty)) { (acc, dependency) =>
        stepName(dependency) match {
          case Some(step) => acc.copy(steps = acc.steps + step)
          case None =>
            val nested = computed(dependency)
            Inputs(acc.internal ++ nested.internal + dependency, acc.steps ++ nested.steps)
        }
      }
    }

    val unassigned = queued
      .indices
      .filter(index =>
        stepName(index).isEmpty &&
          !queued.indices.exists(i => stepName(i).nonEmpty && inputs(i).internal(index))
      )
    val unassignedSinks = unassigned.map(queued(_).sink).mkString(", ")
    require(
      unassigned.isEmpty,
      s"Writes to $unassignedSinks are neither job arguments nor read by a write to a job argument, " +
        "so they can not be assigned to a step"
    )

    queued
      .indices
      .flatMap(stepName)
      .distinct
      .map { name =>
        val own = queued.indices.filter(stepName(_).contains(name))
        val stepInputs = own.map(inputs)
        val included = (own ++ stepInputs.flatMap(_.internal)).distinct.sorted
        PlannedStep(
          Step(name, stepInputs.flatMap(_.steps).distinct.filter(_ != name).sorted),
          included.map(queued)
        )
      }
  }

  private def execute(write: Write[?, ?]): Unit =
    write match {
      case Write(dataset, sink, partitioner) => sink match {
          case Sink.Path(basePath, format) =>
            runner.execute(dataset.writeToPath(partitioner.path(basePath), format))
          case Sink.Table(identifier, location) => runner.execute(dataset.writeToTable(identifier, location))
          case Sink.Test(verifiers) =>
            val verify = verifiers.getVerifier(partitioner)
            val collected = privateCollect(dataset)
            val _ = verify(collected)
        }
    }
}

object TydaJobContext {

  /** An independently executable part of a job. */
  final case class Step(name: String, dependsOn: Seq[String])

  private final case class Write[T, P <: Partitioner](ds: Dataset[T], sink: Sink[T, P], partitioner: P)
  private final case class PlannedStep(step: Step, writes: Seq[Write[?, ?]])

  /** Inputs of a write: the internal writes it reads, directly or through other
    * internal writes, and the steps those reads end at.
    */
  private final case class Inputs(internal: Set[Int], steps: Set[String])

  private enum Location {
    case Path(path: String)
    case Table(identifier: String)

    def contains(other: Location): Boolean =
      (this, other) match {
        case (Path(base), Path(path)) => path.startsWith(base)
        case (Table(identifier), Table(otherIdentifier)) => identifier == otherIdentifier
        case _ => false
      }
  }

  private def withSlash(path: String): String = if path.endsWith("/") then path else path + "/"

  private def sinkLocation(sink: Sink[?, ?]): Option[Location] =
    sink match {
      case Sink.Path(basePath, _) => Some(Location.Path(withSlash(basePath)))
      case Sink.Table(identifier, _) => Some(Location.Table(identifier))
      case Sink.Test(_) => None
    }

  private def readLocations[T](ds: Dataset[T]): Seq[Location] =
    Dataset.api[T].collect(ds, [t] => readLocation(_))

  private def readLocation[T](ds: Dataset[T]): Option[Location] =
    ds match {
      case Dataset.ReadPath(path, _, _, _, _) => Some(Location.Path(withSlash(path)))
      case Dataset.ReadPathWithHivePartitions(basePath, _, _, _, _, _) =>
        Some(Location.Path(withSlash(basePath)))
      case Dataset.ReadPartitionsPaths(path, _) => Some(Location.Path(withSlash(path)))
      case Dataset.ReadTable(identifier, _, _, _) => Some(Location.Table(identifier))
      case Dataset.ReadTablePartitionsPaths(identifier, _, _) => Some(Location.Table(identifier))
      // The tree api treats the wrapped read as a leaf, so it has to be unwrapped here
      case Dataset.ReadWithMetadata(read) => readLocation(read)
      case _ => None
    }
}
