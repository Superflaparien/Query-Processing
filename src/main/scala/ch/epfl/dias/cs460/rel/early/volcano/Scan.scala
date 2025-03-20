package ch.epfl.dias.cs460.rel.early.volcano

import ch.epfl.dias.cs460.helpers.builder.skeleton
import ch.epfl.dias.cs460.helpers.rel.RelOperator.{NilTuple, Tuple}
import ch.epfl.dias.cs460.helpers.store.{RowStore, ScannableTable, Store}
import org.apache.calcite.plan.{RelOptCluster, RelOptTable, RelTraitSet}

import scala.jdk.CollectionConverters._

/**
  * @inheritdoc
  * @see [[ch.epfl.dias.cs460.helpers.builder.skeleton.Scan]]
  * @see [[ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator]]
  */
class Scan protected (
    cluster: RelOptCluster,
    traitSet: RelTraitSet,
    table: RelOptTable,
    tableToStore: ScannableTable => Store
) extends skeleton.Scan[
      ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator
    ](cluster, traitSet, table)
    with ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator {

  protected val scannable: Store = tableToStore(
    table.unwrap(classOf[ScannableTable])
  )

  // Is of the form : List<RelDataTypeField> -> which contains getName, getIndex, getType and isDynamicStar
  private var prog = getRowType.getFieldList.asScala.map(_ => 0)

  //private val numCols: Int = getRowType.getFieldList.asScala.length
  private var currentIndex: Int = 0


  /**
    * @inheritdoc
    */
  override def open(): Unit = {
    currentIndex = 0
  }


  /**
    * @inheritdoc
    */
  override def next(): Option[Tuple] = {
    if (currentIndex < scannable.getRowCount.toInt) { // TODO : Will this cause problem ?
      scannable match {
        // For a row-oriented store, simply retrieve the row.
        case rs: RowStore =>
          val r = Some(rs.getRow(currentIndex))
          currentIndex += 1
          r
        // For a column-oriented store, reconstruct the row by retrieving the i-th element from each column.
        case a =>
          println(s"Unexpected type: ${a.getClass.getName}")
          None
        //case cs: ColumnStore =>
        //  prog.indices.map(i => cs.getColumn(i)(currentIndex)).toArray
      }
    } else {
      None
    }
  }

  /**
    * @inheritdoc
    */
  override def close(): Unit = {

    currentIndex = 0
  }
}
