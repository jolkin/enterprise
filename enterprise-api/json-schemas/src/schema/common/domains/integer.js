module.exports = ({ annotations, extendedInteger, integerRange }) => ({
  title: "Integer Domain",
  description: "Describes an integer domain",

  type: "object",

  properties: {
    $type: {
      "const": "integerDomain"
    },
    $annotations: annotations
  },
  required: ["$type"],

  oneOf: [
    {
      properties: {
        maxValue: extendedInteger,
        minValue: extendedInteger
      },
      required: ["maxValue", "minValue"]
    },
    {
      properties: {
        ranges: {
          type: "array",
          items: integerRange,
          uniqueItems: true
        }
      },
      required: ["ranges"]
    },
    {
      properties: {
        value: {
          type: "integer"
        }
      },
      required: ["value"]
    }
  ]
})
