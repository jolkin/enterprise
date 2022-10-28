module.exports = {
  title: "Extended Number",
  description: "JSON does not define infinities or NaN, so this exists to describe numbers that can range to infinity or not be a number.",

  oneOf: [
    {
      type: "number"
    },
    {
      const: "Infinity"
    },
    {
      const: "-Infinity"
    },
    {
      const: "NaN"
    }
  ]
}
