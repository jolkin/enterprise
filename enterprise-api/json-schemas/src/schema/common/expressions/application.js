const makeIf = function (name, obj) {
  return {
    if: {
      properties: {
        $type: {
          const: `${name}Application`
        }
      }
    },
    then: obj
  }
}

module.exports = ({
  expressions_applications_activep,
  expressions_applications_agentSeparation,
  expressions_applications_allDiffExcept,
  expressions_applications_allDiff,
  expressions_applications_and,
  expressions_applications_circuit,
  expressions_applications_constraintActiveP,
  expressions_applications_cumulative,
  expressions_applications_element,
  expressions_applications_episodeActiveP,
  expressions_applications_equal,
  expressions_applications_equivalence,
  expressions_applications_ge,
  expressions_applications_gt,
  expressions_applications_implication,
  expressions_applications_le,
  expressions_applications_linearEq,
  expressions_applications_linearGe,
  expressions_applications_linearGt,
  expressions_applications_linearLe,
  expressions_applications_linearLt,
  expressions_applications_lt,
  expressions_applications_normalCdf,
  expressions_applications_not,
  expressions_applications_obstacleAvoidance,
  expressions_applications_or,
  expressions_applications_simpleTemporal,
  expressions_applications_stateVariable,
  expressions_applications_subcircuit,
  expressions_applications_withinGeometry

}) => ({
  title: "Application Expression",
  description: "Represents the application of a function.",

  allOf: [
    makeIf("activep", expressions_applications_activep),
    makeIf("agentSeparation", expressions_applications_agentSeparation),
    makeIf("allDiffExcept", expressions_applications_allDiffExcept),
    makeIf("allDiff", expressions_applications_allDiff),
    makeIf("and", expressions_applications_and),
    makeIf("circuit", expressions_applications_circuit),
    makeIf("constraintActiveP", expressions_applications_constraintActiveP),
    makeIf("cumulative", expressions_applications_cumulative),
    makeIf("element", expressions_applications_element),
    makeIf("episodeActiveP", expressions_applications_episodeActiveP),
    makeIf("equal", expressions_applications_equal),
    makeIf("<->", expressions_applications_equivalence),
    makeIf("ge", expressions_applications_ge),
    makeIf("gt", expressions_applications_gt),
    makeIf("->", expressions_applications_implication),
    makeIf("le", expressions_applications_le),
    makeIf("linear=", expressions_applications_linearEq),
    makeIf("linear>=", expressions_applications_linearGe),
    makeIf("linear>", expressions_applications_linearGt),
    makeIf("linear<=", expressions_applications_linearLe),
    makeIf("linear<", expressions_applications_linearLt),
    makeIf("lt", expressions_applications_lt),
    makeIf("normalCdf", expressions_applications_normalCdf),
    makeIf("not", expressions_applications_not),
    makeIf("obstacleAvoidance", expressions_applications_obstacleAvoidance),
    makeIf("or", expressions_applications_or),
    makeIf("simpleTemporal", expressions_applications_simpleTemporal),
    makeIf("stateVar", expressions_applications_stateVariable),
    makeIf("subcircuit", expressions_applications_subcircuit),
    makeIf("withinGeometry", expressions_applications_withinGeometry)
  ]
})
