const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("withinGeometry", {
    agentPosition: {
      type: "array",
      items: expression
    },
    geometry: {
      oneOf: [
        { $ref: "https://geojson.org/schema/Polygon.json" },
        { $ref: "https://geojson.org/schema/Point.json" },
        { $ref: "https://geojson.org/schema/LineString.json" },
      ]
    }
  }),
  required: ["geometry"]
})
