module.exports = ({ annotations, domain, id }) => ({
  title: "Variable",
  description: "Describes a variable that can take a value from a domain.",

  type: "object",

  properties: {
    $id: id,
    $type: {
      const: "variable"
    },
    $annotations: annotations,

    conditional: {
      description: "If true, this variable is conditional. Its activation can be controlled using the activep expression.",
      type: "boolean",
      default: false
    },
    domain,
    uncontrollable: {
      description: "If true, the value of this variable is chosen by the environment or another agent.",
      type: "boolean",
      default: false
    }
  },
  required: ["domain"]
})
