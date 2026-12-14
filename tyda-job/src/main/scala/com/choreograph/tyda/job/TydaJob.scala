package com.choreograph.tyda.job

import org.slf4j.LoggerFactory

import com.choreograph.tyda.BuildInfo
import com.choreograph.tyda.Dataset
import com.choreograph.tyda.Runner
import com.choreograph.tyda.RunnerArgs
import com.choreograph.tyda.table.ArgsParser
import com.choreograph.tyda.table.Partitioner
import com.choreograph.tyda.table.Partitioner.Creator
import com.choreograph.tyda.table.Sink
import com.choreograph.tyda.table.SourceSinkTraversal

/** @param step
  *   When set only the writes of this step are executed, see [[TydaJob.steps]].
  */
final case class TydaJobArgs(runner: RunnerArgs, step: Option[String] = None) derives ArgsParser
object TydaJobArgs {
  /* Currently we can not define this on RunnerArgs as ArgsParser is defined in tyda-table and runner args in
   * tyda. */
  given ArgsParser[RunnerArgs] = ArgsParser.derived
}

/** Base class for Tyda jobs.
  *
  * Note: Most implementations of this class are objects and therefore do not
  * need to be serialized themselves. However, not extending [[Serializable]]
  * makes it impossible for subclasses to be serialized. So out of convenience
  * we extend [[Serializable]] here.
  */
abstract class TydaJob[JobArgs](using
    parser: => ArgsParser[JobArgs],
    traversal: => SourceSinkTraversal[JobArgs]
) extends Serializable {
  given TydaJob[JobArgs] = this
  def argsParser: ArgsParser[JobArgs] = parser
  /* We cache the traversal here to avoid deriving it multiple times without adding boilerplate to the job
   * class */
  def sourceSinkTraversal: SourceSinkTraversal[JobArgs] = traversal

  private val logger = LoggerFactory.getLogger(getClass)

  final def main(args: Array[String]): Unit =
    logger.info(s"Starting ${getClass.getName.stripSuffix("$")} (${BuildInfo.gitDescribe})")
    if args.contains("--help") then
      Console.println(s"TydaJob options:\n${ArgsParser.help[TydaJobArgs]}\n")
      Console.println(s"  ${TydaJob
          .describeStepsFlag}\n    Print the steps of the job as JSON without running it\n")
      Console.println(s"Job ${getClass.getName.stripSuffix("$")} options:\n${ArgsParser.help[JobArgs]}")
      System.exit(0)

    val describeSteps = args.contains(TydaJob.describeStepsFlag)
    ArgsParser.parse[TydaJobArgs, JobArgs](args.toSeq.filterNot(_ == TydaJob.describeStepsFlag)) match {
      case Right((_, jobArgs)) if describeSteps => Console.println(TydaJob.stepsJson(steps(jobArgs)))
      case Right((tydaArgs, jobArgs)) =>
        val context: TydaJobContext = new TydaJobContext(tydaArgs, getClass.getName)
        run(jobArgs)(using context)
        tydaArgs.step match {
          case Some(step) => context.run(step, sourceSinkTraversal.namedSinks(jobArgs))
          case None => context.run()
        }
      case Left(error) => throw new IllegalArgumentException(s"Error parsing arguments: ${error.formatted}")
    }

  /** Plans the job without running it and returns the steps it consists of.
    *
    * Each sink argument is written by its own step, named after the argument.
    * Steps can be run independently with `--step <name>`, as long as the steps
    * they depend on have been run before.
    */
  final def steps(cliArgs: JobArgs): Seq[TydaJobContext.Step] = {
    val context = TydaJobContext(TydaJob.PlanningRunner)
    run(cliArgs)(using context)
    context.steps(sourceSinkTraversal.namedSinks(cliArgs))
  }

  extension [T, V, P <: Partitioner: Creator.From[V] as creator](
      dataset: Dataset[T]
  )(using context: TydaJobContext) {
    def write(sink: Sink[T, P], partitionValue: V): Unit =
      context.write(dataset, sink, creator.create(partitionValue))
  }

  extension [T](dataset: Dataset[T])(using context: TydaJobContext) {

    /** Checkpoints the dataset.
      *
      * Checkpointing means the data up until this point will be stored, and any
      * downstream operations will reuse the stored data. Crucially, this means
      * that data lineage is truncated.
      *
      * Note: The arg should be provided as job input, in order to support unit
      * testing.
      */
    def checkpoint(arg: CheckpointArg): Dataset[T] = context.checkpoint(dataset, arg)
  }

  /** @param cliArgs
    *   A case class capturing the command-line arguments required for the job,
    *   including the processing date
    */
  def run(cliArgs: JobArgs)(using TydaJobContext): Unit
}

object TydaJob {
  private val describeStepsFlag = "--describe-steps"

  private def stepsJson(steps: Seq[TydaJobContext.Step]): String = {
    def string(s: String): String = s"\"${s.replace("\\", "\\\\").replace("\"", "\\\"")}\""
    steps
      .map(step =>
        s"""{"step": ${string(step.name)}, "dependsOn": [${step.dependsOn.map(string).mkString(", ")}]}"""
      )
      .mkString("[\n  ", ",\n  ", "\n]")
  }

  /** Runner used to plan a job, jobs must not depend on data while planning. */
  private object PlanningRunner extends Runner {
    private def unsupported: Nothing =
      throw new UnsupportedOperationException("Jobs can not access data while their steps are planned")

    def execute(ds: Dataset.Action): Unit = unsupported
    def collect[T](ds: Dataset[T]): Seq[T] = unsupported
    def explain[T](ds: Dataset[T]): String = unsupported
    def explain(action: Dataset.Action): String = unsupported
  }
}
