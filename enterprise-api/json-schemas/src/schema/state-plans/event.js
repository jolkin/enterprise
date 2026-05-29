module.exports = ({ annotations, domains_integer, domains_real, id }) => ({
  title: "Event",
  description: "An event is a special type of variable that represents a point in time. It must have a numeric domain.",

  type: "object",

  properties: {
    $id: id,
    $type: {
      const: "event"
    },
    $annotations: annotations,

    conditional: {
      description: "If true, this variable is conditional. Its activation can be controlled using the activep expression.",
      type: "boolean",
      default: false
    },
    domain: {
      oneOf: [
        domains_integer,
        domains_real
      ]
    },
    uncontrollable: {
      description: "If true, the value of this variable is chosen by the environment or another agent.",
      type: "boolean",
      default: false
    }
  },
  required: ["domain"]
})
