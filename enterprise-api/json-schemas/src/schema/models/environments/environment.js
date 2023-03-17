module.exports = ({ annotations, id }) => ({
  title: "Environment",
  description: "Describes obstacles and points of interest in an environment.",

  type: "object",

  properties: {
    $id: id,
    $type: {
      const: "environment"
    },
    $annotations: annotations
  },
  anyOf: [
    { $ref: "https://geojson.org/schema/FeatureCollection.json" },
    {
      properties: {
        features: {
          items: {
            properties: {
              properties: {
                properties: {
                  $annotations: annotations,
                  is3dObstacle: {
                    type: "boolean"
                  },
                  isSafeRegion: {
                    type: "boolean"
                  },
                  obstacleSource: {
                    type: "string",
                    enum: ["depth", "slope", "current", "artificial"]
                  },
                  elev: {
                    description: "Decimal meters above sea level.",
                    type: "number"
                  }
                },
                required: ["obstacleSource", "elev"]
              }
            }
          }
        }
      }
    }
  ],
  required: ["$id"]
})
