module.exports = ({ annotations, expression, id }) => ({
  title: "Constraint",
  description: "A constraint over variables.",

  type: "object",

  properties: {
    $id: id,
    $type: {
      const: "constraint"
    },
    $annotations: annotations,

    expression,
    conditional: {
      description: "If true, this constraint is conditional. Its activation can be controlled using the constraintActiveP expression.",
      type: "boolean",
      default: false
    },
    contingent: {
      description: "If true, this constraint is on nature. The scope of the constraint must contain at least one uncontrollable variable.",
      type: "boolean",
      default: false
    }
  },
  required: ["expression"]
})
