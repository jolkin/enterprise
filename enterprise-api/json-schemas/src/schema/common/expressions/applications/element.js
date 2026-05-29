const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("element", {
    elements: {
      type: "array",
      items: expression
    },
    index: expression,
    value: expression,
    isOneIndexed: {
      description: "Assumed false if omitted.",
      type: "boolean",
      default: false
    },
    indices: {
      description: "An array the same length as values that names each element in values.",
      type: "array"
    }
  }),
  required: ["elements", "index", "value"]
})
