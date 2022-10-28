const def = require("./defs.js")

module.exports = ({ id }) => ({
  ...def("constraintActiveP", {
    x: id
  }),

  required: ["x"]
})
