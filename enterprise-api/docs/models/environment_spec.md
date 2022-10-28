# Scouts Environments

We have decided to specify `Environment` objects using the GeoJSON format, as specified in RFC 7946. The full specification is [here](https://tools.ietf.org/html/rfc7946#section-3.1.6). GeoJSON adheres to the JSON standard, but specifies what fields are necessary for geographic geometries. Specifically, we leverage the GeoJSON specifications for `FeatureCollection` and `Polygon`, but we strengthen the specification for the `properties` of these objects.


## Environment Specification

An `Environment` is a `FeatureCollection` that contains an array of `Polygon` objects. The required fields for an `Environment` are shown below. 

```javascript
{
  "type": "FeatureCollection",
  "features": [...],                // An array of Polygons
  "properties": {
    "name": "5mCostaRica",          // A string
    "id": 12345,                    // A unique integer id
    "boundingPolygon": {...},       // A Polygon that defines the bounds of the Environment
    "annotations": {...}            // Any JSON object or null
  }
}
```


## Polygon Specification

- `Polygon` coordinates are expressed as arrays. These are in the form `[decimal longitude, decimal latitude, decimal elevation]` expressed in the WGS 84 datum. For 2D obstacles, the elevation parameter is optional, but for 3D obstacles, the elevation parameter is required. The elevation parameter represents the height in meters above the reference ellipsoid.  For our purposes, we can assume this to be sea level. For example, `elevation=-50.0` would refer to 50m below sea level.

- 2D obstacles and 3D obstacles are distinguished by the `is3dObstacle` property. If `is3dObstacle=false`, the obstacle is a 2D obstacle. If `is3dObstacle=true`, the obstacle is a 3D obstacle

- For 2D obstacles, `Polygon` coordinates must be ordered in a counterclockwise fashion. Holes within a `Polygon` are ordered in a clockwise fashion.

- Polygons can represent obstacles that must be avoided or safe regions that the AUVs must remain inside. These two cases are  distinguished by the property `isSafeRegion`, with the default being `false`. In other words, if the polygon is not explicitly marked as a safe region, it is an obstacle.

- Obstacles can be derived from different sources. For example, obstacles can be derived from the underlying bathymetry via depth constraints or slope constraints. Besides the bathymetry, obstacles can also arise from shipping lanes, high current regions, political boundaries, etc. The `obstacleSource` property is used to distinguish between these different cases. For example, `obstacleSource="depth"` would indicate an obstacle that was derived via a depth constraint.

```javascript
{
  "type": "Feature",
  "geometry": {
    "type": "Polygon",
    "coordinates": [                // An array, where the first element describes the boundary and each
        [                           // subsequent element describes a hole. Boundaries and holes are both
            [100.0, 0.0, -3.0],     // arrays, and each element of those arrays indicates the location of
            [101.0, 0.0, -3.0],     // a vertex. This example is a box with no holes.
            [101.0, 1.0, -3.0],   
            [100.0, 1.0, -3.0],   
            [100.0, 0.0, -3.0]
        ]
    ]
  },
  "properties": {
    "annotations": null,            // Any JSON object or null
    "is3dObstacle": false,          // A boolean
    "isSafeRegion": false,          // A boolean
    "obstacleSource": "depth",      // A string
    "elev": -3.0                    // A decimal elevation in meters above sea level
  }
}
```