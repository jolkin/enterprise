module.exports = ({ annotations }) => ({
  title: "Enumerated Domain",
  description: "Describes a domain whose values are simply enumerated",

  type: "object",

  properties: {
    $type: {
      const: "enumeratedDomain"
    },
    $annotations: annotations,

    value: {
      type: "array",
      items: {
        not: {
          type: "object"
        }
      },
      uniqueItems: true
    }
  },
  required: ["$type", "values"]
})
