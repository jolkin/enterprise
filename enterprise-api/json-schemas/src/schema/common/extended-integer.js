module.exports = {
  title: "Extended Integer",
  description: "JSON does not define infinities, so this exists to describe integers that can range to infinity.",

  oneOf: [
    {
      type: "integer"
    },
    {
      const: "Infinity"
    },
    {
      const: "-Infinity"
    }
  ]
}
