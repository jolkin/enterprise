const def = require("./defs.js")

module.exports = ({ id }) => ({
  ...def("episodeActiveP", {
    x: id
  }),

  required: ["x"]
})
