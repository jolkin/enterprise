module.exports = ({ annotations, id, component }) => ({
  title: "Metadata",
  description: "Metadata information for an executive or planner",

  type: "object",

  properties: {
    $id: id,
    $type: {
      const: "metadata"
    },
    $annotations: annotations,

    name: {
      type: "string"
    },
    version: {
      type: "string"
    },
    components: {
      type: "array",
      items: component
    },
    configuration: {
      description: "A list of sub-executives, if any.",
      type: "array",
      items: { type: "string" }
    }
  },
  required: ["name", "version"]

})