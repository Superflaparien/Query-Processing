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
  private var rightBuffer: List[LateTuple] = Nil
  private var rightIndex: Int = 0

  /**
    * @inheritdoc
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
    */
  override def next(): Option[LateTuple] = ???

  /**
    * @inheritdoc
    */
  override def close(): Unit = ???
}
