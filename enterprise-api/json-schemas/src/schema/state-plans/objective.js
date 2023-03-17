module.exports = ({ annotations, expression }) => ({
  title: "Objective",
  description: "Describes the objective of a problem.",

  type: "object",

  properties: {
    $annotations: annotations,

    direction: {
      enum: ["min", "max"]
    },
    expression
  },
  required: ["direction", "expression"]
})
