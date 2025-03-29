package ch.epfl.dias.cs460.rel.early.volcano.late

import ch.epfl.dias.cs460.helpers.builder.skeleton
import ch.epfl.dias.cs460.helpers.rel.RelOperator.{LateTuple, NilLateTuple, Tuple}
import org.apache.calcite.rex.RexNode

/**
  * @inheritdoc
  *
  * @see [[ch.epfl.dias.cs460.helpers.builder.skeleton.Join]]
  * @see [[ch.epfl.dias.cs460.helpers.rel.late.volcano.naive.Operator]]
  */
class LateJoin(
               left: ch.epfl.dias.cs460.helpers.rel.late.volcano.naive.Operator,
               right: ch.epfl.dias.cs460.helpers.rel.late.volcano.naive.Operator,
               condition: RexNode
             ) extends skeleton.Join[
  ch.epfl.dias.cs460.helpers.rel.late.volcano.naive.Operator
](left, right, condition)
  with ch.epfl.dias.cs460.helpers.rel.late.volcano.naive.Operator {
  /**
    * Hint: you need to use methods getLeftKeys and getRightKeys
    * to implement joins
    */

  private var currentLeft: Option[LateTuple] = None
  private var rightBuffer: List[LateTuple] = Nil
  private var rightIndex: Int = 0

  /**
   * @inheritdoc
   * Initialize operator
   */
  override def open(): Unit = {
    left.open()
    right.open()
    // Put right tuples into a buffer.
    val buffer = scala.collection.mutable.Buffer[LateTuple]()
    var t = right.next()
    while (t.isDefined) {
      buffer.append(t.get)
      t = right.next()
    }
    rightBuffer = buffer.toList

    // Fetch the first left tuple and reset right index.
    currentLeft = left.next()
    rightIndex = 0
  }

  /**
   * @inheritdoc
   * return The next joined LateTuple if a match is found, otherwise None
   */
  override def next(): Option[LateTuple] = {
    // Loop while there is a left tuple to process.
    while (currentLeft.isDefined) {

      // Scan through all the right tuples.
      while (rightIndex < rightBuffer.length) {
        val rightTuple = rightBuffer(rightIndex)
        rightIndex += 1
        val leftTuple = currentLeft.get

        // Check if all join keys match. // Use zip and forall to optimise (and avoid a for loop with index)
        val joinMatch = getLeftKeys.zip(getRightKeys).forall { case (key_left, key_right) =>
          leftTuple.value(key_left) == rightTuple.value(key_right)
        }

        if (joinMatch) {
          return Some(LateTuple(leftTuple.vid, leftTuple.value ++ rightTuple.value))
        }
      }

      // End of rightBuffer. Move to the next left tuple and restart rightBuffer scan.
      currentLeft = left.next()
      rightIndex = 0
    }

    // None if no more tuples.
    None
  }


  /**
   * @inheritdoc
   * Closes the join operator
   */
  override def close(): Unit = {
    left.close()
    right.close()
  }
}
