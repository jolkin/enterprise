module.exports = ({ annotations, id }) => ({
  title: "Chance Constraint",
  description: "A chance constraint describes a set of constraints that can be violated with a specified probability.",

  type: "object",

  properties: {
    $id: id,
    $type: {
      const: "chanceConstraint"
    },
    $annotations: annotations,

    constraints: {
      description: "References to constraints contained in the chance constraint.",
      type: "array",
      items: id
    },
    failureProbability: {
      description: "The maximum allowed probability of violating the constraints.",
      type: "number",
      exclusiveMinimum: 0,
      exclusiveMaximum: 1
    }
  },
  required: ["$id", "constraints", "failureProbability"]
})
