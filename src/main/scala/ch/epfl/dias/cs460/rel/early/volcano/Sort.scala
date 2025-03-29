package ch.epfl.dias.cs460.rel.early.volcano

import ch.epfl.dias.cs460.helpers.builder.skeleton
import ch.epfl.dias.cs460.helpers.rel.RelOperator.{Elem, Tuple}
import org.apache.calcite.rel.RelCollation
import org.apache.calcite.rel.RelFieldCollation

import scala.util.control.Breaks.{break, breakable}

import scala.jdk.CollectionConverters._

/**
  * @inheritdoc
  * @see [[ch.epfl.dias.cs460.helpers.builder.skeleton.Sort]]
  * @see [[ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator]]
  */
class Sort protected (
    input: ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator,
    collation: RelCollation,
    offset: Option[Int],
    fetch: Option[Int]
) extends skeleton.Sort[
      ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator
    ](input, collation, offset, fetch)
    with ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator {
  /**
    * Hint: See superclass documentation for info on collation i.e.
    * sort keys and direction
    */
  
  // Holds the sorted tuples after processing all input.
  private var sortedTuples: Seq[Tuple] = Seq.empty
  // A pointer to the next tuple to return.
  private var currentIndex: Int = 0

  /**
   * @inheritdoc 
   *
   * Open the input operator, collect and sort tuples,
   * then apply offset and fetch restrictions.
   */
  override def open(): Unit = {
    input.open()
    // Collect all tuples from the input operator.
    var tuples = Seq.empty[Tuple]
    var maybeTuple = input.next()
    while (maybeTuple.isDefined) {
      tuples = tuples :+ maybeTuple.get
      maybeTuple = input.next()
    }

    // Sort the tuples based on the collation.
    // TODO is there a way to sort only 'fetch' an amount of tuples ? (may add for efficiency)
    sortedTuples = tuples.sortWith { (t1, t2) =>
      compareTuples(t1, t2)
    }

    // Apply offset if defined.
    sortedTuples = offset match {
      case Some(off) => sortedTuples.drop(off)
      case None => sortedTuples
    }

    // Apply fetch (limit) if defined.
    sortedTuples = fetch match {
      case Some(f) => sortedTuples.take(f)
      case None => sortedTuples
    }

    // Reset the pointer for iteration.
    currentIndex = 0
  }


  // Compares two tuples based on the collation sort keys and direction defined in the collation.
  // returns true if t1 should come before t2.
  private def compareTuples(t1: Tuple, t2: Tuple): Boolean = {
    var ret:Boolean = false

    // Get the sort criteria (field collations)
    val collationFields: List[RelFieldCollation] =
      collation.getFieldCollations.asScala.toList

    // Breakable loop to be able to get out early if we find the ordering early.
    breakable {
      for (oneCollationField <- collationFields) {
        // Get values to compare.
        val index = oneCollationField.getFieldIndex
        val v1 = t1(index)
        val v2 = t2(index)

        var compare = 0

        // Compare the values
        // 'Try-Catch' in case a and b are not comparable. (theoretically should not happen but is there just in case)
        try {
          compare = (v1, v2) match {
            // Assume that we can compare a and b.
            // TODO Is there another way to do this without Comparable requirements ? (type test for Comparable[Any] cannot be checked at runtime, could cause issue)
            case (a: Comparable[Any], b: Comparable[Any]) => a.compareTo(b)
            case _ => 0 // If problem, default to 0 (equality). Should probably never happen.
          }
        } catch
          case exception: Exception => compare = 0 // If a and b not comparable,


        if (compare != 0) {
          // Determine the order based on the sort direction.
          // TODO is there something to do with the other cases ?         ALL CASES : ASCENDING, STRICTLY_ASCENDING, DESCENDING, STRICTLY_DESCENDING, CLUSTERED
          ret = if (oneCollationField.getDirection.isDescending)
            compare > 0
          else
            compare < 0

          break
        }
      }
    }

    ret
  }

  /** 
   *
   * @inheritdoc 
   * return the next tuple in the sorted order, None if no more
   * */
  override def next(): Option[Tuple] = {
    if (currentIndex < sortedTuples.size) {
      val tuple = sortedTuples(currentIndex)
      currentIndex += 1
      Some(tuple)
    } else {
      None
    }
  }

  /**
   * @inheritdoc
   * Close the sort operator
   */
  override def close(): Unit = {
    input.close()
    sortedTuples = Seq.empty
    currentIndex = 0
  }
}
