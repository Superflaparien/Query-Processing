package ch.epfl.dias.cs460.rel.early.volcano

import ch.epfl.dias.cs460.helpers.builder.skeleton
import ch.epfl.dias.cs460.helpers.rel.RelOperator.{NilTuple, Tuple}
import org.apache.calcite.rex.RexNode

/**
  * @inheritdoc
  * @see [[ch.epfl.dias.cs460.helpers.builder.skeleton.Join]]
  * @see [[ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator]]
  */
class Join(
    left: ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator,
    right: ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator,
    condition: RexNode
) extends skeleton.Join[
      ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator
    ](left, right, condition)
    with ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator {
  /**
    * Hint: you need to use methods getLeftKeys and getRightKeys
    * to implement joins
    */

  private var currentLeft: Option[Tuple] = None
  private var rightBuffer: IndexedSeq[Tuple] = IndexedSeq.empty
  private var rightIndex: Int = 0

  /**
    * @inheritdoc
    */
  override def open(): Unit = {
    left.open()
    right.open()
    // Materialize right tuples into a buffer.
    val buffer = scala.collection.mutable.Buffer[Tuple]()
    var t = right.next()
    while (t.isDefined) {
      buffer.append(t.get)
      t = right.next()
    }
    rightBuffer = buffer.toIndexedSeq

    // Fetch the first left tuple and reset right index.
    currentLeft = left.next()
    rightIndex = 0
  }

  /**
    * @inheritdoc
    */
  override def next(): Option[Tuple] = {
    // Loop while there is a left tuple to process.
    while (currentLeft.isDefined) {
      
      // Scan through the materialized right tuples.
      while (rightIndex < rightBuffer.length) {
        val rightTuple = rightBuffer(rightIndex)
        rightIndex += 1
        val leftTuple = currentLeft.get

        // Check if all join keys match.
        val joinMatch = getLeftKeys.zip(getRightKeys).forall { case (lk, rk) =>
          // Assumes that leftTuple(lk) and rightTuple(rk) are comparable.
          leftTuple(lk) == rightTuple(rk)
        }
        if (joinMatch) {
          // Combine the left and right tuple.
          // Adjust as needed if Tuple is not directly a Seq.
          val combined = leftTuple.toSeq ++ rightTuple.toSeq
          return Some(combined)
        }
      }
      
      // End of rightBuffer. Move to the next left tuple and reset rightBuffer index.
      currentLeft = left.next()
      rightIndex = 0
    }
    
    // return None if no more tuple in left.
    None
  }

  /**
    * @inheritdoc
    */
  override def close(): Unit = {
    left.close()
    right.close()
  }
}
