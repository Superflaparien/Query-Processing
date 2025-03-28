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
  private var rightBuffer: List[Tuple] = Nil
  private var rightIndex: Int = 0

  /**
    * @inheritdoc
    */
  override def open(): Unit = {
    left.open()
    right.open()
    // Put right tuples into a buffer.
    val buffer = scala.collection.mutable.Buffer[Tuple]()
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
    */
  override def next(): Option[Tuple] = {
    // Loop while there is a left tuple to process.
    while (currentLeft.isDefined) {
      
      // Scan through all the right tuples.
      while (rightIndex < rightBuffer.length) {
        val rightTuple = rightBuffer(rightIndex)
        rightIndex += 1
        val leftTuple = currentLeft.get

        // Check if all join keys match. // Use zip and forall to optimise (and avoid a for loop with index)
        val joinMatch = getLeftKeys.zip(getRightKeys).forall { case (key_left, key_right) =>
          leftTuple(key_left) == rightTuple(key_right)
        }
        // If left and right columns comparaison is true, then combine them and return them.
        if (joinMatch) {
          val combined = leftTuple ++ rightTuple
          // TODO TOVERIFY : Doesn't it take twice the same collumns ? (if Id is in keys, shoudn't we make sure that everything is there only once ?
          return Some(combined)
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
    */
  override def close(): Unit = {
    left.close()
    right.close()
  }
}
