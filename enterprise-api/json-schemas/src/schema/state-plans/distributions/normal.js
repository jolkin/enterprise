module.exports = {
  title: "Normal Distribution",
  distribution: "A normal probability distribution over a single variable",

  type: "object",

  properties: {
    $type: {
      const: "normalDistribution"
    },

    mean: {
      description: "The mean of the distribution.",
      type: "number"
    },
    standardDeviation: {
      description: "The standard deviation of the distribution.",
      type: "number",
      exclusiveMinimum: 0
    }
  },
  required: ["mean", "standardDeviation"]
}
