module.exports = ({ observations_event, observations_var }) => ({
  title: "Observation",
  description: "Describes the observation of some uncontrollable value.",

  allOf: [
    {
      if: {
        properties: {
          $type: {
            const: "eventObservation"
          }
        }
      },
      then: observations_event
    },
    {
      if: {
        properties: {
          $type: {
            const: "varObservation"
          }
        }
      },
      then: observations_var
    }
  ]
})
