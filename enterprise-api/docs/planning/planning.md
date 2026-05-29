# Planning API

## Planning Request

plan termination request
  caller sends
    DELETE /api/planning/v0.[minor]/sessions/[id]

planning request
  caller sends
    POST /api/planning/v0.[minor]/plan
    model
    exogenous plan
    goal plan
    termination conditions
      timeout: [seconds]
      plans: [integer]
      optimal: [boolean]

planning reponse
  planner sends
    201 Created
    [session id]

actual result returned via server sent events [sse]
  caller sends
    GET /api/planning/v0.[minor]/sessions/[id]/events
    Last-Event-Id: [last sse message id string if stream was interrupted]
    [other headers]

  planner sends
    200 OK
    Content-Type: text/event-stream
    [other headers]

    id: [sse message id string]
    event: planFound
    data: [stringified JSON state plan]
    data: ...

    id: [sse message id string]
    event: planFound
    data: [stringified JSON state plan]
    data: ...

    ...

    id: [sse message id string]
    event: termination
    data: ...

sse event types
  planFound
  termination
    type: infeasible, api, userCondition, plansExhausted, abnormal
  relaxation

## Plan Evaluation Request

plan evaluation request
  caller sends
    POST /api/planning/v0.[minor]/evaluate
    model
    exogenous plan
    goal plan

plan evaluation response
  planner sends
    201 Created
    [session id]

actual result returned via server sent events [sse]
  caller sends
    GET /api/v0.[minor]/sessions/[id]/events
    [other headers]

  planner sends
    200 OK
    Content-Type: text/event-stream
    [other headers]

    id: [sse message id string]
    event: evaluation
    data: [objective value]

    id: [sse message id string]
    event: termination
    data: ...

sse event types
  evaluation
  termination
