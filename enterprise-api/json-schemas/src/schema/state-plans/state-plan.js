module.exports = ({
  annotations, chanceConstraint, constraint, episode, id,
  observation, statePlanFeature, statePlanObjective, stateSpace
}) => ({
  title: "State Plan",
  description: "Describes the evolution of a state space over time.",

  type: "object",

  properties: {
    $id: id,
    $type: {
      const: "statePlan"
    },
    $features: {
      type: "array",
      items: statePlanFeature
    },
    $annotations: annotations,

    startEvent: id,
    stateSpace,
    observations: {
      description: "A list of all observations performed in the state plan.",
      type: "array",
      items: observation
    },
    constraints: {
      description: "All constraints on the state plan.",
      type: "array",
      items: constraint
    },
    goalEpisodes: {
      description: "All goal episodes in the state plan.",
      type: "array",
      items: episode
    },
    valueEpisodes: {
      description: "All value episodes in the state plan.",
      type: "array",
      items: episode
    },
    objective: statePlanObjective
  },
  required: ["$features", "startEvent", "stateSpace", "constraints", "goalEpisodes", "valueEpisodes"],

  allOf: [
    {
      if: {
        properties: {
          $features: {
            contains: {
              const: "chanceConstraints"
            }
          }
        }
      },
      then: {
        properties: {
          chanceConstraints: {
            type: "array",
            items: chanceConstraint
          }
        },
        required: ["chanceConstraints"]
      }
    }
  ]
})
