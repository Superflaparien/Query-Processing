package ch.epfl.dias.cs460.rel.early.volcano

import ch.epfl.dias.cs460.helpers.builder.skeleton
import ch.epfl.dias.cs460.helpers.rel.RelOperator.Tuple
import ch.epfl.dias.cs460.helpers.rex.AggregateCall
import org.apache.calcite.util.ImmutableBitSet

import scala.collection.mutable
import scala.jdk.CollectionConverters._

import org.slf4j.LoggerFactory

/**
  * @inheritdoc
  * @see [[ch.epfl.dias.cs460.helpers.builder.skeleton.Aggregate]]
  * @see [[ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator]]
  */
class Aggregate protected (
    input: ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator,
    groupSet: ImmutableBitSet,
    aggCalls: IndexedSeq[AggregateCall]
) extends skeleton.Aggregate[
      ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator
    ](input, groupSet, aggCalls)
    with ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator {
  /**
    * Hint 1: See superclass documentation for semantics of groupSet and aggCalls
    * Hint 2: You do not need to implement each aggregate function yourself.
    * You can use reduce method of AggregateCall
    * Hint 3: In case you prefer a functional solution, you can use
    * groupMapReduce
    */

  //Logger
  //private val logger = LoggerFactory.getLogger(classOf[Aggregate])
  private var processedTupleCount = 0
  //private var groupCount = 0

  //aggCalls.foreach(aggregateCall => aggregateCall.reduce(e1, e2))
  private var results: Iterator[Tuple] = Iterator.empty


  /**
    * @inheritdoc
    */
  override def open(): Unit = {
    // LOG
    processedTupleCount = 0 //Was firstly used for logging but is used so we keep it.
    //groupCount = 0
    //logger.warn("\n=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-")
    //logger.warn("Aggregate Operation Started")
    //logger.warn("Group Set: " + groupSet.asScala.toList)

    input.open()

    // Group using map : (key, value) = (column value, List of aggregated values).
    val groups = mutable.HashMap[List[Any], Array[Any]]() //Use of Mutable map for simplicity.

    // Process all input tuples.
    var maybeTuple = input.next()
    while (maybeTuple.isDefined) {
      val tuple = maybeTuple.get

      // LOG
      processedTupleCount += 1

      // Build the group key.
      val groupKey: List[Any] = groupSet.asScala.toList.map(i => tuple(i)) // Works because ImmutableBitSet.toList returns a List[Int] of column positions,

      // If new group Key, initialize value for each aggCall.
      if (!groups.contains(groupKey)) {
        groups(groupKey) = aggCalls.map(aggCall => aggCall.getArgument(tuple)).toArray

      } else {

        // O.W, update the current aggregated values (reduce new value with currents).
        val aggValues = groups(groupKey)
        for (i <- aggCalls.indices) {
          val aggCall = aggCalls(i)
          val oldValue = aggValues(i) // LOG
          aggValues(i) = aggCall.reduce(aggValues(i), aggCall.getArgument(tuple))
        }
      }
      maybeTuple = input.next()
    }

    // Prepare result iterator. (concat key values)
    if (groupSet.asScala.isEmpty && processedTupleCount == 0) {
      groups(Nil) = aggCalls.map(_.emptyValue).toArray // If no value
    }
    results = groups.iterator.map { (groupKey, aggValues) =>
      (groupKey ++ aggValues).toIndexedSeq
    }

    // LOG Summary
    // logger.warn("Aggregate Operation Summary:")
    // logger.warn("Total Processed Tuples: " + processedTupleCount)
    // logger.warn("Total Unique Groups: " + groupCount)
    // logger.warn("Result Groups: " + groups.size)
  }

  /**
    * @inheritdoc
    */
  override def next(): Option[Tuple] = {
    if (results.hasNext)
      Some(results.next())
    else
      None
  }

  /**
    * @inheritdoc
    */
  override def close(): Unit = {
    input.close()
    results = Iterator.empty
  }
}
