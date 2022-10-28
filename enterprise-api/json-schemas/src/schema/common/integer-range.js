module.exports = ({ extendedInteger }) => ({
  title: "Integer Range",
  description: "Defines a range of integers.",

  type: "array",

  items: extendedInteger,
  maxItems: 2,
  minItems: 2,
  uniqueItems: true
})
