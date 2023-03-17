module.exports = ({ annotations, id }) => ({
  title: "Component",
  description: "Describes a component of an executive",

  type: "object",

  properties: {
    $id: id,
    $type: {
      const: "component"
    },
    $annotations: annotations,

    name: {
      type: "string"
    },
    version: {
      type: "string"
    },
    purpose: {
      type: "string"
    }
  },
  required: ["name", "version"]
})