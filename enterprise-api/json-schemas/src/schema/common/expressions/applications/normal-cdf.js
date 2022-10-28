const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("normalCdf", {
    mu: expression,
    sigma: expression,
    x: expression,
    b: expression,
    tolerance: {
      allOf: [
        expression,
        {
          default: 1e-6
        }
      ]
    }
  }),
  required: ["mu", "sigma", "x", "b"]
})
