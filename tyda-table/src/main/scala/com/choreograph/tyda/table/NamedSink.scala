package com.choreograph.tyda.table

/** A sink together with the name of the argument it is passed in.
  *
  * The name follows the flag naming of [[ArgsParser]], e.g. `outputs-clicks`
  * for a sink in the field `clicks` nested inside the field `outputs`.
  */
final case class NamedSink(name: String, sink: Sink[?, ?])
