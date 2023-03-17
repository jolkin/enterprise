module.exports = ({ annotations, expression, id }) => ({
  title: "State Constraint",
  description: "A constraint over (state) variables that must hold at a single time point.",

  type: "object",

  properties: {
    $id: id,
    $type: {
      const: "stateConstraint"
    },
    $annotations: annotations,

    expression
  },
  required: ["expression"]
})
