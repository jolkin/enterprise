module.exports = ({ extendedNumber }) => ({
  title: "Number Range",
  description: "Defines a range of numbers.",

  type: "object",

  properties: {
    bounds: {
      type: "array",
      items: {
        allOf: [
          extendedNumber,
          {
            not: {
              const: "NaN"
            }
          }
        ]
      },
      maxItems: 2,
      minItems: 2,
      uniqueItems: true
    },
    maxClosed: {
      type: "boolean",
      default: true
    },
    minClosed: {
      type: "boolean",
      default: true
    }
  },
  required: ["bounds"]
})
