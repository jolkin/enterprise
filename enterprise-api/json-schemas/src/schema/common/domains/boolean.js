module.exports = ({ annotations }) => ({
  title: "Boolean Domain",
  description: "describes a boolean valued domain.",

  type: "object",

  properties: {
    $type: {
      const: "booleanDomain"
    },
    $annotations: annotations,

    value: {
      description: "Optional. If present, the boolean domain has a single element. Else, both true and false are in the domain.",
      type: "boolean"
    }
  },
  required: ["$type"]
})
