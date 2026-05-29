const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("not", {
    x: expression
  }),
  required: ["x"]
})
