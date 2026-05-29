const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("linear<=", {
    c: {
      type: "array",
      items: expression
    },
    x: {
      type: "array",
      items: expression
    },
    b: expression
  }),
  required: ["c", "x", "b"]
})
