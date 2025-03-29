package ch.epfl.dias.cs460.rel.early.volcano.late

import ch.epfl.dias.cs460.helpers.builder.skeleton
import ch.epfl.dias.cs460.helpers.rel.RelOperator.{LateTuple, NilLateTuple}

/**
  * @inheritdoc
  *
  * @see [[ch.epfl.dias.cs460.helpers.builder.skeleton.Stitch]]
  * @see [[ch.epfl.dias.cs460.helpers.rel.late.volcano.naive.Operator]]
  */
class Stitch protected(
                              left: ch.epfl.dias.cs460.helpers.rel.late.volcano.naive.Operator,
                              right: ch.epfl.dias.cs460.helpers.rel.late.volcano.naive.Operator
                            ) extends skeleton.Stitch[
  ch.epfl.dias.cs460.helpers.rel.late.volcano.naive.Operator
](left, right)
  with ch.epfl.dias.cs460.helpers.rel.late.volcano.naive.Operator {


  private var currentLeft: Option[LateTuple] = None
  private var currentRight: Option[LateTuple] = None

  /**
    * @inheritdoc
    */
  override def open(): Unit = {
    left.open()
    right.open()
    currentLeft = left.next()
    currentRight = right.next()

  }

  /**
    * @inheritdoc
    *
    * Get the next tuple that is in both right and left and combine them
    */
  override def next(): Option[LateTuple] = {
    while(currentRight.isDefined && currentRight.isDefined) {

      //  If VID do not match, go get next.
      // (we can assume increasing order)
      if(currentRight.get.vid > currentLeft.get.vid) {
        currentLeft = left.next()

      } else
        if (currentRight.get.vid < currentLeft.get.vid){
        currentRight = right.next()

      } else {
          // Both right and left have same VID. We need to combine them
          val combinedTuple = currentLeft.get.value ++ currentRight.get.value
          val result = LateTuple(currentLeft.get.vid, combinedTuple)

          currentLeft = left.next()
          currentRight = right.next()
          return Some(result)
      }


    }
    None //No more tuples (or error).
  }

  /**
    * @inheritdoc
    */
  override def close(): Unit = {
    right.close()
    left.close()
    currentLeft = None
    currentRight = None
  }
}
