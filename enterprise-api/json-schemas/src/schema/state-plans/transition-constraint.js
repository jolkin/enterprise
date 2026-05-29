module.exports = ({ annotations, expression, id }) => ({
  title: "Transition Constraint",
  description: "A constraint over (state) variables at successive time points.",

  type: "object",

  properties: {
    $id: id,
    $type: {
      const: "transitionConstraint"
    },
    $annotations: annotations,

    expression
  },
  required: ["expression"]
})
