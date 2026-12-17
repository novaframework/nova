# Graceful shutdown

Nova includes built-in graceful shutdown support for safe deployments. When the BEAM VM receives a `SIGTERM` signal (or the application is stopped), Nova will:

1. Wait an optional delay for load balancers to stop routing traffic
2. Suspend the Cowboy listeners (stop accepting new connections)
3. Let keep-alive connections close after their next response
4. Ask the connections left to close, letting the requests they are serving finish
5. Kill the connections still open when the drain timeout is up, and stop the listeners

This ensures that active requests are served before the node exits.

## Drain from your application's `prep_stop/1`

OTP stops applications in the reverse order it started them, so your application and the applications started after Nova, such as a database pool, stop before Nova and its listeners do. A request that reaches a stopped process or a closed pool in that time fails. To prevent that, call `nova:drain/0` from the `prep_stop/1` of your bootstrap application (the `bootstrap_application` in Nova's configuration), so the listeners are drained before it stops. The drain covers every listener Nova has started, including those that `nova_sup:add_application/2` started for other Nova applications (see [Running several Nova applications](multi-app.md)):

```erlang
-module(my_app_app).
-behaviour(application).

-export([start/2, prep_stop/1, stop/1]).

start(_StartType, _StartArgs) ->
    my_app_sup:start_link().

prep_stop(State) ->
    nova:drain(),
    State.

stop(_State) ->
    ok.
```

Nova's own drain then finds no listeners left and returns at once, without waiting `shutdown_delay` again. A call while a drain runs waits for it to finish.

The listeners stay stopped until Nova itself restarts. If your application can be stopped and started again while Nova keeps running, as some test suites do, drain only when the node is shutting down:

```erlang
prep_stop(State) ->
    case init:get_status() of
        {stopping, _} -> nova:drain();
        _ -> ok
    end,
    State.
```

## Configuration

The following parameters can be set under the `nova` key in your `sys.config`:

| Key | Description | Default |
|-----|-------------|---------|
| `shutdown_delay` | Milliseconds to wait before suspending the listeners. Gives load balancers time to remove the node from their routing pool. | `0` |
| `shutdown_close_window` | How long, in milliseconds, responses carry `connection: close`, so HTTP/1.1 keep-alive connections close after their next response. Keep it a bit longer than Cowboy's `request_timeout`. Ends early once no connections are left. | `6000` |
| `shutdown_drain_timeout` | How long, in milliseconds, connections get to finish their requests and close after the close window. Connections still open after it are killed, so size it for your longest requests. | `15000` |

Each value must be a non-negative integer. Nova refuses to start otherwise.

Example configuration:

```erlang
{nova, [
    {bootstrap_application, my_app},
    {shutdown_delay, 5000},
    {shutdown_drain_timeout, 15000}
]}
```

`connection: close` relies on `nova_stream_h`, which is in the default `stream_handlers`. If you set your own `stream_handlers`, keep it in the list, ahead of the handlers whose responses it should see.

## Kubernetes deployments

When deploying Nova to Kubernetes, the shutdown sequence interacts with the pod lifecycle:

1. A new pod starts and passes its readiness probe
2. Kubernetes sends `SIGTERM` to the old pod
3. **In parallel**: the pod is removed from Service endpoints and the BEAM receives the signal

There is a propagation delay (typically 1-5 seconds) between Kubernetes sending `SIGTERM` and all load balancers/proxies updating their routing tables. During this window, new requests can still arrive at the shutting-down pod.

### Recommended settings

Set `shutdown_delay` to cover the propagation window:

```erlang
{nova, [
    {bootstrap_application, my_app},
    {shutdown_delay, 5000},
    {shutdown_drain_timeout, 15000}
]}
```

A `preStop` hook that sleeps does the same job before `SIGTERM` is sent. Either works. If you use both, the delays add up, and both count against `terminationGracePeriodSeconds`.

Set `terminationGracePeriodSeconds` in your pod spec higher than the sum of `shutdown_delay`, `shutdown_close_window` and `shutdown_drain_timeout`, plus the time your applications take to stop, to avoid a `SIGKILL` before the drain completes:

```yaml
spec:
  terminationGracePeriodSeconds: 30
  containers:
    - name: my_app
      # ...
```

> #### Important
>
> Without `shutdown_delay` or a `preStop` sleep, you may see occasional 502 errors during rolling deployments because requests reach a pod that has already stopped accepting connections.

### Health probes

If you use readiness probes, your health endpoint should reflect the application state. During shutdown, the endpoint should return an error status so Kubernetes stops routing traffic sooner. The [nova_resilience](https://github.com/novaframework/nova_resilience) library provides a health gate that automatically returns 503 during shutdown.

## How it works

Both `nova:drain/0` and Nova's own `prep_stop/1` run this drain on every listener Nova has started that is still running:

1. **Delay**: Sleep for `shutdown_delay` milliseconds. During this time, the listeners are still active and serving requests normally. This covers the load balancer propagation window.
2. **Suspend**: Call `ranch:suspend_listener/1` on every listener, so no new TCP connections are accepted. Existing connections continue to be served.
3. **Close window**: For up to `shutdown_close_window` milliseconds, `nova_stream_h` adds `connection: close` to every response, so an HTTP/1.1 keep-alive connection closes after its next response. Closing it between two requests instead could cut off a request the client has just sent. The window ends early once no connections are left.

   Idle connections close by themselves at Cowboy's `request_timeout` (5 seconds by default), so keep the window longer than that. Then the only idle connections left for the next step are those whose last response started before the window and ended late in it, such as a long streamed reply. If you raise `request_timeout`, raise `shutdown_close_window` too. HTTP/2, websocket and other long-lived connections don't close during the window, so with such clients it runs its full length. HTTP/2 drops the header; GOAWAY in the next step does that job.
4. **Close**: Ask every connection left to close, all at once. An HTTP/2 connection sends GOAWAY, accepts new streams for another second (Cowboy's `goaway_initial_timeout`), and lets its open streams finish. An HTTP/1.1 connection finishes the request it is serving, or closes at once if idle. Nova sets Cowboy's `goaway_complete_timeout` to `shutdown_drain_timeout` unless your Cowboy options set it, so HTTP/2 requests get as long as HTTP/1.1 requests do. It takes the value when the listener starts, so changing `shutdown_drain_timeout` at runtime doesn't change it. A websocket connection is closed without a close frame, so its client sees code 1006.
5. **Stop**: Once no connections are left, or once `shutdown_drain_timeout` has passed since step 4 started, kill the connections still open and call `cowboy:stop_listener/1` on every listener. Ranch logs an error for every connection killed, so size the timeout for your longest requests. A `shutdown_drain_timeout` of `0` kills every connection, requests in flight included, as soon as the close window ends.

After the drain, OTP proceeds with the normal supervision tree shutdown.
