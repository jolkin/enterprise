module.exports = ({ annotations, numberRange }) => ({
  title: "Real Domain",
  description: "Describes a real valued domain.",

  type: "object",

  properties: {
    $type: {
      "const": "realDomain"
    },
    $annotations: annotations
  },
  required: ["$type"],

  oneOf: [
    numberRange,
    {
      properties: {
        ranges: {
          type: "array",
          items: numberRange,
          uniqueItems: true
        }
      },
      required: ["ranges"]
    },
    {
      properties: {
        value: {
          type: "number"
        }
      },
      required: ["value"]
    }
  ]
})
