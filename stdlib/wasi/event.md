---
title: Event
---

Subscriptions to system events, such as clock timeouts and file descriptor readiness.

<details disabled>
<summary tabindex="-1">Added in <code>0.8.0</code></summary>
No other changes yet.
</details>

```grain
from "@std/wasi/event" include Event
```

```grain
let sleep = nanoseconds => {
  let subscription = {
    id: 0L,
    contents: SubscriptionClock{
      clock: Time.Monotonic,
      timeout: nanoseconds,
      precision: 1L,
      flags: [],
    },
  }
  Event.pollOneoff([subscription])
}
```

## Types

Type declarations included in the Event module.

### Event.**EventType**

```grain
enum EventType {
  Clock,
  FdRead,
  FdWrite,
}
```

Type of a subscription to an event or its occurrence.

Variants:

```grain
Clock
```

The time value of the `SubscriptionClock` clock has
reached its timeout.

```grain
FdRead
```

The `SubscriptionFdRead` file descriptor has data
available for reading. This event always triggers for regular files.

```grain
FdWrite
```

The `SubscriptionFdWrite` file descriptor has capacity
available for writing. This event always triggers for regular files.

### Event.**EventRWFlags**

```grain
enum EventRWFlags {
  FdReadWriteHangup,
}
```

The state of the file descriptor subscribed to with
`EventType.FdRead` or `EventType.FdWrite`.

Variants:

```grain
FdReadWriteHangup
```

The peer of this socket has closed or disconnected.

### Event.**EventFdReadWrite**

```grain
record EventFdReadWrite {
  nbytes: Int64,
  flags: Option<EventRWFlags>,
}
```

The contents of an `Event` when its type is `EventType.FdRead` or
`EventType.FdWrite`.

Fields:

| name     | type                   | description                                           |
| -------- | ---------------------- | ----------------------------------------------------- |
| `nbytes` | `Int64`                | The number of bytes available for reading or writing. |
| `flags`  | `Option<EventRWFlags>` | The state of the file descriptor, if any.             |

### Event.**Event**

```grain
record Event {
  id: Int64,
  error: Number,
  eventType: EventType,
  fdReadWrite: Option<EventFdReadWrite>,
}
```

An event that occurred.

Fields:

| name          | type                       | description                                                                                                                       |
| ------------- | -------------------------- | --------------------------------------------------------------------------------------------------------------------------------- |
| `id`          | `Int64`                    | The `id` of the subscription that this event occurred for.                                                                        |
| `error`       | `Number`                   | If non-zero, an error that occurred while processing the subscription request.                                                    |
| `eventType`   | `EventType`                | The type of event that occurred.                                                                                                  |
| `fdReadWrite` | `Option<EventFdReadWrite>` | The contents of the event, if it is an `EventType.FdRead` or<br/>`EventType.FdWrite`. `EventType.Clock` events ignore this field. |

### Event.**SubClockFlags**

```grain
enum SubClockFlags {
  SubscriptionClockAbstime,
}
```

Flags determining how to interpret the timeout of a `SubscriptionClock`.

Variants:

```grain
SubscriptionClockAbstime
```

If set, treat the timeout as an absolute timestamp of the subscription's
clock. If clear, treat the timeout relative to the current time value of
that clock.

### Event.**SubscriptionDescription**

```grain
enum SubscriptionDescription {
  SubscriptionClock{
    clock: Time.Clock,
    timeout: Int64,
    precision: Int64,
    flags: List<SubClockFlags>,
  },
  SubscriptionFdRead{
    fileDescriptor: File.FileDescriptor,
  },
  SubscriptionFdWrite{
    fileDescriptor: File.FileDescriptor,
  },
}
```

The description of an event subscription, and its configuration.

Variants:

```grain
SubscriptionClock{
  clock: Time.Clock,
  timeout: Int64,
  precision: Int64,
  flags: List<SubClockFlags>,
}
```

Subscribes to an `EventType.Clock` event.

Fields:

| name        | type                  | description                                                                                         |
| ----------- | --------------------- | --------------------------------------------------------------------------------------------------- |
| `clock`     | `Time.Clock`          | The clock against which to compare the timestamp.                                                   |
| `timeout`   | `Int64`               | The absolute or relative timestamp.                                                                 |
| `precision` | `Int64`               | The amount of time that the implementation may wait additionally<br/>to coalesce with other events. |
| `flags`     | `List<SubClockFlags>` | Flags specifying whether the timeout is absolute or relative.                                       |

```grain
SubscriptionFdRead{
  fileDescriptor: File.FileDescriptor,
}
```

Subscribes to an `EventType.FdRead` event.

Fields:

| name             | type                  | description                                                              |
| ---------------- | --------------------- | ------------------------------------------------------------------------ |
| `fileDescriptor` | `File.FileDescriptor` | The file descriptor on which to wait for it to become ready for reading. |

```grain
SubscriptionFdWrite{
  fileDescriptor: File.FileDescriptor,
}
```

Subscribes to an `EventType.FdWrite` event.

Fields:

| name             | type                  | description                                                              |
| ---------------- | --------------------- | ------------------------------------------------------------------------ |
| `fileDescriptor` | `File.FileDescriptor` | The file descriptor on which to wait for it to become ready for writing. |

### Event.**Subscription**

```grain
record Subscription {
  id: Int64,
  contents: SubscriptionDescription,
}
```

Subscription to an event.

Fields:

| name       | type                      | description                                                                                            |
| ---------- | ------------------------- | ------------------------------------------------------------------------------------------------------ |
| `id`       | `Int64`                   | A user-provided identifier, returned as `Event.id` on the events that<br/>occur for this subscription. |
| `contents` | `SubscriptionDescription` | The description of the event to which to subscribe.                                                    |

## Values

Functions and constants included in the Event module.

### Event.**pollOneoff**

<details disabled>
<summary tabindex="-1">Added in <code>0.8.0</code></summary>
No other changes yet.
</details>

```grain
pollOneoff:
  (subscriptions: List<Subscription>) => Result<List<Event>, Exception>
```

Concurrently polls for the occurrence of a set of events, blocking until at least one of them occurs.

Parameters:

| param           | type                 | description                      |
| --------------- | -------------------- | -------------------------------- |
| `subscriptions` | `List<Subscription>` | The events to which to subscribe |

Returns:

| type                             | description                                                                           |
| -------------------------------- | ------------------------------------------------------------------------------------- |
| `Result<List<Event>, Exception>` | `Ok(events)` of the events which occurred if successful or `Err(exception)` otherwise |

Examples:

```grain
Event.pollOneoff([
  {
    id: 0L,
    contents: SubscriptionClock{
      clock: Time.Monotonic,
      timeout: 1_000_000_000L,
      precision: 1L,
      flags: [],
    },
  },
]) // Sleeps for one second without busy-waiting
```

