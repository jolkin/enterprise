module.exports = ({ objective }) => ({
  title: "State plan objective",
  description: "The objective function for a state plan.",

  oneOf: [
    {
      enum: [
        "minTime"
      ]
    },
    objective
  ]
})
