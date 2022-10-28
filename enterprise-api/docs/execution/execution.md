#+TITLE: Execute API
#+AUTHOR: MIT MERS Group

The execute API for executives is the common entry point to executives when
actions are to be performed. It allows the executive to plan, dispatch the
plan, monitor the execution of the plan, and replan if necessary. Additionally,
the execute API allows a user to use the executive to just dispatch (without
planning) by providing a fully grounded state plan as the goal.

* Endpoints

** =/api/v0.1/execute=

   This endpoint is for initiating the execution process. You need to POST an
   [[file:../schemas/json/v0.3.0/execution-request.json][execution request]] to this endpoint and it will return an [[file:../schemas/json/v0.3.0/execution-response.json][execution response]]
   object on success. The response contains an =executionId= which can be used
   to monitor and modify this execution request.

** =/api/v0.1/execution-sessions/:executionId/status=

   This endpoint allows a caller to monitor an ongoing execution session. This
   endpoint uses the [[https://developer.mozilla.org/en-US/docs/Web/API/Server-sent_events][Server Sent Events (SSE) specification]] to send back
   real-time updates on the status of the execution.


* Local Variables :noexport:
Local Variables:
org-link-file-path-type: relative
End:

## Execution Request

execution request
  caller sends
    POST /api/execution/v0.[minor]/execute
    model
    exogenous plan
    goal plan

  executive will have to append current state to exogenous plan
  model may need to be extended to specify actual vehicles/individuals/etc
    for the executive to dispatch actions to

execution reponse
  executive sends
    201 Created     --> meaning: syntactically correct, not necessarily semantically
    [session id]

actual result returned via server sent events [sse]
  caller sends
    GET /api/execution/v0.[minor]/sessions/[id]/events
    [other headers]

  executive sends
    200 OK
    Content-Type: text/event-stream
    [other headers]

    id: [sse message id string]
    event: planFound
    data: [stringified JSON state plan]
    data: ...

    id: [sse message id string]
    event: eventExecuted
    data: [stringified JSON state plan]
    data: ...

    ...

    id: [sse message id string]
    event: termination
    data: ...

sse event types
  planFound
  planModified
  eventExecuted
    type: activityStart, activityEnd
    time: [real number]
  termination
    type: infeasible, api, abnormal
