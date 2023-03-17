const def = require("./defs.js")

module.exports = ({ stateSpaceRef }) => ({
  ...def("le", {
    from: stateSpaceRef,
    to: stateSpaceRef,
    lowerBound: {
      type: {
        oneOf: [
          {
            type: "number"
          },
          {
            const: "-Infinity"
          }
        ]
      },
      default: "-Infinity"
    },
    upperBound: {
      type: {
        oneOf: [
          {
            type: "number"
          },
          {
            const: "Infinity"
          }
        ]
      },
      default: "Infinity"
    }
  }),
  required: ["from", "to"]
})
