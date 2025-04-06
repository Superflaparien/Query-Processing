package ch.epfl.dias.cs460.rel.early.volcano.late.qo

import ch.epfl.dias.cs460.helpers.builder.skeleton.logical.{LogicalFetch, LogicalStitch}
import ch.epfl.dias.cs460.helpers.qo.rules.skeleton.LazyFetchFilterRuleSkeleton
import ch.epfl.dias.cs460.helpers.store.late.rel.late.volcano.LateColumnScan
import ch.epfl.dias.cs460.rel.early.volcano.late.LateFilter
import org.apache.calcite.plan.{RelOptRuleCall, RelRule}
import org.apache.calcite.rel.RelNode
import org.apache.calcite.rel.logical.LogicalFilter
import org.apache.calcite.rex.RexNode
import org.slf4j.LoggerFactory

import java.util

/**
  * RelRule (optimization rule) that finds a reconstruct operator that
  * stitches a filtered column (scan then filter) with the late materialized
  * tuple and transforms stitching into a fetch operator followed by a filter.
  *
  * To use this rule: LazyFetchProjectRule.Config.DEFAULT.toRule()
  *
  * @param config configuration parameters of the optimization rule
  */
class LazyFetchFilterRule protected (config: RelRule.Config)
  extends LazyFetchFilterRuleSkeleton(
    config
  ) {

  private val logger = LoggerFactory.getLogger(classOf[LazyFetchRule])

  override def onMatchHelper(call: RelOptRuleCall): RelNode = {
    // Get operator and arguments
    // Operator = stitch. args are input and lateColumnScan
    logger.warn("-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=")
    call.getRelList.forEach(a => logger.warn("NHP2 : " + a.getClass))
    logger.warn("NHP2 : A")
    val lateScan = call.rel(3).asInstanceOf[LateColumnScan]
    logger.warn("NHP2 : B")
    val empty_proj : java.util.List[? <: org.apache.calcite.rex.RexNode] = new util.ArrayList[RexNode]()

    // 'Stitch', Something, Filter, ColumnSCAN
    // TODO, do something about None. We should get something else.
    val fetch = new LogicalFetch(call.rel(1), lateScan.deriveRowType, lateScan.getColumn, Some(empty_proj))

    logger.warn("NHP2 : C")

    val condition  = call.rel(2).asInstanceOf[LogicalFilter].getCondition

    logger.warn("NHP2 : D")
    val filter = LogicalFilter.create(fetch, condition)
    logger.warn("NHP2 : E")

    // Register the transformation with the planner.
    call.transformTo(filter)
    logger.warn("NHP2 : F")
    filter
  }
}

object LazyFetchFilterRule {

  /**
    * Instance for a [[LazyFetchFilterRule]]
    */
  val INSTANCE = new LazyFetchFilterRule(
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
              b2.operand(classOf[LogicalFilter])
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
