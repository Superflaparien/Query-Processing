package ch.epfl.dias.cs460.rel.early.volcano.late.qo

import ch.epfl.dias.cs460.helpers.builder.skeleton.logical.{LogicalFetch, LogicalStitch}
import ch.epfl.dias.cs460.helpers.qo.rules.skeleton.LazyFetchRuleSkeleton
import ch.epfl.dias.cs460.helpers.store.late.LateStandaloneColumnStore
import ch.epfl.dias.cs460.helpers.store.late.rel.late.volcano.LateColumnScan
import org.apache.calcite.plan.{RelOptRuleCall, RelRule}
import org.apache.calcite.rel.RelNode
import org.apache.calcite.rel.logical.LogicalFilter
import org.apache.calcite.rex.RexNode
import org.slf4j.LoggerFactory

import java.util

/**
  * RelRule (optimization rule) that finds an operator that stitches a new column
  * to the late materialized tuple and transforms stitching into a fetch operator.
  *
  * To use this rule: LazyFetchRule.Config.DEFAULT.toRule()
  *
  * @param config configuration parameters of the optimization rule
  */
class LazyFetchRule protected (config: RelRule.Config)
  extends LazyFetchRuleSkeleton(
    config
  ) {

  private val logger = LoggerFactory.getLogger(classOf[LazyFetchRule])

  override def onMatchHelper(call: RelOptRuleCall): RelNode = {
    // Get operator and arguments
    // Operator = stitch. args are input and lateColumnScan
    logger.warn("\n-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=")
    call.getRelList.forEach(a => logger.warn("NHP : " + a.getClass))
    val lateScan = call.rel(2).asInstanceOf[LateColumnScan]
    val empty_proj : java.util.List[? <: org.apache.calcite.rex.RexNode] = new util.ArrayList[RexNode]()
    val fetchType = call.rel(0).asInstanceOf[LogicalStitch].deriveRowType
    logger.warn("NHP : fetchtype = " + fetchType)
    logger.warn("NHP : latescan row type = " + lateScan.deriveRowType)
    //logger.warn("NHP : other row type = " + call.rel(1).asInstanceOf[LogicalFilter].getRowType)


    val fetch = new LogicalFetch(call.rel(1), lateScan.getRowType, lateScan.getColumn, None) //Some(empty_proj))

    // Register the transformation with the planner.
    call.transformTo(fetch)
    fetch
  }
}

object LazyFetchRule {

  /**
    * Instance for a [[LazyFetchRule]]
    */
  val INSTANCE = new LazyFetchRule(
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
              b2.operand(classOf[LateColumnScan])
              // of any inputs
              .anyInputs()
          )
      )
  )
}
