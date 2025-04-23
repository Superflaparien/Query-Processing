package ch.epfl.dias.cs460.rel.early.volcano.late

import ch.epfl.dias.cs460.helpers.builder.skeleton
import ch.epfl.dias.cs460.helpers.builder.skeleton.logical.LogicalFetch
import ch.epfl.dias.cs460.helpers.rel.RelOperator.{LateTuple, NilLateTuple, Tuple}
import ch.epfl.dias.cs460.helpers.rel.late.volcano.naive.Operator
import ch.epfl.dias.cs460.helpers.store.late.LateStandaloneColumnStore
import org.apache.calcite.rel.`type`.RelDataType
import org.apache.calcite.rex.RexNode
import org.slf4j.LoggerFactory

import scala.jdk.CollectionConverters.CollectionHasAsScala

class Fetch protected (
                              input: ch.epfl.dias.cs460.helpers.rel.late.volcano.naive.Operator,
                              fetchType: RelDataType,
                              column: LateStandaloneColumnStore,
                              projects: Option[java.util.List[_ <: RexNode]],
                            ) extends skeleton.Fetch[
  ch.epfl.dias.cs460.helpers.rel.late.volcano.naive.Operator
](input, fetchType, column, projects)
  with ch.epfl.dias.cs460.helpers.rel.late.volcano.naive.Operator {
  //lazy val evaluator: Tuple => Tuple =
  //  eval(projects.get.asScala.toIndexedSeq, fetchType)

  private val logger = LoggerFactory.getLogger(classOf[Fetch])
  lazy val evaluator: Tuple => Tuple =
    if (projects.isEmpty || projects.get.isEmpty)
      (t: Tuple) =>
        t
    else
      eval(projects.get.asScala.toIndexedSeq, fetchType)




  /**
    * @inheritdoc
    */
  override def open(): Unit = {
    input.open()
  }

  /**
    * @inheritdoc
    */
  override def next(): Option[LateTuple] = {
    val nextTuple = input.next()
    if (nextTuple.isDefined) {

      val vid = nextTuple.get.vid
      if (vid < column.getRowCount) {

        if(projects.isDefined && !projects.get.isEmpty) {
          logger.warn("FETCH_LOGGER : Only columnScan")
          Some(LateTuple(vid, IndexedSeq(column.getElement(vid).get)))
        } else {
          val temp = column.getElement(vid).get
          val end = evaluator(nextTuple.get.value :+ temp)
          logger.warn("FETCH_LOGGER : " +
            "\n nextTyple.get = " + nextTuple.get.value +
            "\n column element = " + column.getElement(vid).get +
            "\n FetchType = " + fetchType +
            "\n Projects = " + projects +
            "\n fetchedEval Value = " + temp +
            "\n end value = " + end)
          Some(LateTuple(vid, end)) //nextTuple.get.value ++ column.getElement(vid)))
        }


      } else {
        logger.warn("NHP0: ERROR FETCH VID")
        None
      }
    } else {
      None
    }
  }




  /**
    * @inheritdoc
    */
  override def close(): Unit = {
    input.close()
  }
}

object Fetch {
  def create(
              input: Operator,
              fetchType: RelDataType,
              column: LateStandaloneColumnStore,
              projects: Option[java.util.List[_ <: RexNode]]
            ): LogicalFetch = {
    new Fetch(input, fetchType, column, projects)
  }
}

