const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("activep", {
    x: expression
  }),

  required: ["x"]
})
