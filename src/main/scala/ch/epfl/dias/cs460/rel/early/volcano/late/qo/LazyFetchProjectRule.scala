package ch.epfl.dias.cs460.rel.early.volcano.late.qo

import ch.epfl.dias.cs460.helpers.builder.skeleton.logical
import ch.epfl.dias.cs460.helpers.builder.skeleton.logical.{LogicalFetch, LogicalStitch}
import ch.epfl.dias.cs460.helpers.qo.rules.skeleton.LazyFetchProjectRuleSkeleton
import ch.epfl.dias.cs460.helpers.store.late.rel.late.volcano.LateColumnScan
import org.apache.calcite.plan.{RelOptRuleCall, RelRule}
import org.apache.calcite.rel.{AbstractRelNode, RelNode}
import org.apache.calcite.rel.logical.LogicalProject
import org.apache.calcite.rex.{RexNode, RexUtil}
import org.slf4j.LoggerFactory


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
    call.getRelList.forEach(a => logger.warn("NHP3 : " + a.getClass))
    val lateScan = call.rel(3).asInstanceOf[LateColumnScan]
    val projects = call.rel(2).asInstanceOf[LogicalProject]

    var s: String = "NHP3 : projects = " + projects + " class = " + projects.getClass
    if (!projects.getProjects.isEmpty) {
      s = s + " Projs = "
      projects.getProjects.forEach(p => s = s + " " + p + " = [Class = " + p.getClass + ", Type = " + p.getType + "]")
    }
    logger.warn(s)

    val originalProjs = projects.getProjects
    val shift: Int = call.rel(1).asInstanceOf[AbstractRelNode].getRowType.getFieldCount
    logger.warn(" NHP3 : shift = " + shift + " projs type = " + originalProjs.getClass)


    // 'Stitch', Something, Project, ColumnScan
    val fetch = new LogicalFetch(call.rel(1), lateScan.getRowType, lateScan.getColumn, Some(RexUtil.shift(originalProjs, shift)))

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