package ch.epfl.dias.cs460.rel.early.volcano.late.qo

import ch.epfl.dias.cs460.helpers.builder.skeleton.logical
import ch.epfl.dias.cs460.helpers.builder.skeleton.logical.{LogicalFetch, LogicalStitch}
import ch.epfl.dias.cs460.helpers.qo.rules.skeleton.LazyFetchProjectRuleSkeleton
import ch.epfl.dias.cs460.helpers.store.late.rel.late.volcano.LateColumnScan
import org.apache.calcite.plan.{RelOptRuleCall, RelRule}
import org.apache.calcite.rel.{AbstractRelNode, RelNode}
import org.apache.calcite.rel.logical.LogicalProject
import org.apache.calcite.rex.{RexInputRef, RexNode, RexUtil}
import org.slf4j.LoggerFactory

import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.collection.mutable.Buffer

/**
  * RelRule (optimization rule) that finds a reconstruct operator that stitches
  * a new expression (projection over one column) to the late materialized tuple
  * and transforms stitching into a fetch operator with projections.
  *
  * To use this rule: LazyFetchProjectRule.Config.DEFAULT.toRule()
  *
  * @param config configuration parameters of the optimization rule
  */
class LazyFetchProjectRule protected (config: RelRule.Config)
  extends LazyFetchProjectRuleSkeleton(
    config
  ) {

  private val logger = LoggerFactory.getLogger(classOf[LazyFetchRule])

  override def onMatchHelper(call: RelOptRuleCall): RelNode = {
    // Get operator and arguments
    // Operator = stitch. args are input and lateColumnScan
    logger.warn("-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=")
    //call.getRelList.forEach(a => logger.warn("NHP3 : " + a.getClass))
    val lateScan = call.rel(3).asInstanceOf[LateColumnScan]
    val projects = call.rel(2).asInstanceOf[LogicalProject]
    val input = call.rel(1).asInstanceOf[LogicalProject]

    val originalProjs = projects.getProjects
    val shift: Int = input.getRowType.getFieldCount
    // PROJECT = Ditch a column.


    val stitch  = call.rel(0).asInstanceOf[LogicalStitch]

    var projects_list : mutable.Buffer[org.apache.calcite.rex.RexNode] = RexUtil.shift(originalProjs, shift).asScala

    logger.warn("NHP3 : project_list base = " + projects_list)
    var fetchingType = stitch.getRowType

    //if (!input.getProjects.isEmpty) {
    //  logger.warn("NHP3 : take all")
//
    //  // assume `input: RelNode` is your upstream rel
    //  val falseInput = LogicalStitch.create(input, lateScan)
    //  fetchingType = falseInput.getRowType
    //  val rexBuilder = falseInput.getCluster.getRexBuilder
    //  val nFields = fetchingType.getFieldCount
//
    //  // build a Buffer[RexNode] with one RexInputRef per input field
    //  val projects_list: collection.mutable.Buffer[RexNode] =
    //    (0 until nFields).map { idx =>
    //      // makeInputRef takes (RelDataType type, int index)
    //      rexBuilder.makeInputRef(
    //        fetchingType.getFieldList.get(idx).getType,
    //        idx
    //      )
    //    }.toBuffer
//
    //}

    logger.warn("NHP3 projects :" + projects_list)

    //val projects_list : mutable.Buffer[org.apache.calcite.rex.RexNode] = input.getProjects.asScala ++ RexUtil.shift(originalProjs, shift).asScala

    // 'Stitch', Something, Project, ColumnScan
    val fetch = new LogicalFetch(input, fetchingType, lateScan.getColumn, Some(projects_list.asJava))

    // Register the transformation with the planner.
    call.transformTo(fetch)
    fetch
  }
}

object LazyFetchProjectRule {

  /**
    * Instance for a [[LazyFetchProjectRule]]
    */
  val INSTANCE = new LazyFetchProjectRule(
    // By default, get an empty configuration
    RelRule.Config.EMPTY
      // and match:
      .withOperandSupplier((b: RelRule.OperandBuilder) =>
        // A node of class classOf[LogicalStitch]
        b.operand(classOf[LogicalStitch])
          // that has inputs:
          .inputs(
            b1 =>
              // A node that is a LateColumnScan
              b1.operand(classOf[RelNode])
                // of any inputs
                .anyInputs(),
            b2 =>
              // A node that is a LateColumnScan
              b2.operand(classOf[LogicalProject])
                // of any inputs
                .oneInput(
                  b3 =>
                    b3.operand(classOf[LateColumnScan])
                      .anyInputs()
                )
          )
      )
  )
}