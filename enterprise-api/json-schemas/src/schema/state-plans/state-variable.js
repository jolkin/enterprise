module.exports = ({ annotations, domain, id }) => ({
  title: "State Variable",
  description: "Describes a variable whose value can change over time.",

  type: "object",

  properties: {
    $id: id,
    $type: {
      const: "stateVariable"
    },
    $annotations: annotations,

    conditional: {
      description: "If true, this variable is conditional. Its activation can be controlled using the activep expression.",
      type: "boolean",
      default: false
    },
    range: domain,
    timeDomain: domain,
    uncontrollable: {
      description: "If true, the value of this variable is chosen by the environment or another agent.",
      type: "boolean",
      default: false
    }
  },
  required: ["range", "timeDomain"]
})
