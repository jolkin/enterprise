const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("equal", {
    left: expression,
    right: expression
  }),
  required: ["left", "right"]
})
