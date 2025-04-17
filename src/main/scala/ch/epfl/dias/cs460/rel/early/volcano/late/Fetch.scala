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

  lazy val evaluator: Tuple => Tuple =
    if (projects.isEmpty || projects.get.isEmpty)
      (t: Tuple) => t
    else
      eval(projects.get.asScala.toIndexedSeq, fetchType)


  private val logger = LoggerFactory.getLogger(classOf[Fetch])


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
        logger.warn("NHP4 : " +
          "\n nextTyple.get = " + nextTuple.get.value +
          "\n column element = " + column.getElement(vid).get +
          "\n FetchType = " + fetchType + "\n\n")
        val end = evaluator(nextTuple.get.value :+ column.getElement(vid).get)
        Some(LateTuple(vid, end)) //nextTuple.get.value ++ column.getElement(vid)))
      } else {
        logger.warn("NHP0: ERROR FETCH VID")
        None
      }
    } else {
      None
    }
  }

  /*
  case None => None
    case Some(lt: LateTuple) =>
      // Fetch the missing column value using the virtual ID
      val fetchedValue = column.getElement(lt.vid)
      // Combine the already-materialized tuple with the newly fetched value.
      // Here we assume that the tuple is a sequence-like structure.
      val combinedTuple: Tuple = lt.value :+ fetchedValue
      // Apply any projection expressions if provided; otherwise, this should be the identity.
      val projectedTuple = evaluator(combinedTuple)
      Some(LateTuple(lt.vid, projectedTuple))
   */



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

