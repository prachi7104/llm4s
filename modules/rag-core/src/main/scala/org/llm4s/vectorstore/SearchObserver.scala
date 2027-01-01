package org.llm4s.vectorstore

import org.llm4s.error.Safety
import org.llm4s.types.Result

import scala.concurrent.duration.*
import scala.util.Try

/** The two searches a hybrid search is made of. */
private[llm4s] enum SearchLeg {
  case Vector, Keyword
}

/**
 * Runs each part of a [[HybridSearcher]] search, so that it can time it and see its result (#4293). It is used on the
 * thread of the search, one observer for one search.
 */
private[llm4s] trait SearchObserver {

  /** Runs `search`, the one query of `leg`, and returns its result unchanged. */
  def leg[A](leg: SearchLeg)(search: => Result[Seq[A]]): Result[Seq[A]]

  /** Runs `fuse`, which joins the results of both legs. */
  def fusion[A](fuse: => A): A
}

private[llm4s] object SearchObserver {

  /** Runs each part and keeps nothing. */
  val none: SearchObserver = new SearchObserver {
    def leg[A](leg: SearchLeg)(search: => Result[Seq[A]]): Result[Seq[A]] = search
    def fusion[A](fuse: => A): A                                          = fuse
  }
}

/**
 * Keeps what each leg of one search returned before fusion, and the time each part took. A leg that did not run has
 * neither. An exception from a store is kept as the leg's error and thrown on, the same object; an interruption is
 * not kept.
 */
final private[llm4s] class SearchRecord extends SearchObserver {
  private var legs   = Map.empty[SearchLeg, (FiniteDuration, Result[Int])]
  private var fusing = Option.empty[FiniteDuration]

  def leg[A](leg: SearchLeg)(search: => Result[Seq[A]]): Result[Seq[A]] = {
    val startedAt = System.nanoTime()
    val outcome   = Try(search)
    val took      = (System.nanoTime() - startedAt).nanos
    legs += leg -> (took -> outcome.fold(e => Left(Safety.fromThrowable(e)), _.map(_.size)))
    outcome.get
  }

  def fusion[A](fuse: => A): A = {
    val startedAt = System.nanoTime()
    val fused     = fuse
    fusing = Some((System.nanoTime() - startedAt).nanos)
    fused
  }

  /** How many results `leg` returned before fusion, or its error. `None` when it did not run. */
  def candidates(leg: SearchLeg): Option[Result[Int]] = legs.get(leg).map(_._2)

  /** How long `leg` took, also when it failed. */
  def duration(leg: SearchLeg): Option[FiniteDuration] = legs.get(leg).map(_._1)

  /** How long joining the two results took. `None` when they were not joined. */
  def fusionDuration: Option[FiniteDuration] = fusing
}
