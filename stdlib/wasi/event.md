---
title: Event
---

Subscriptions to system events, such as clock timeouts and file descriptor readiness.

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
from "@std/wasi/event" include Event
```

## Types

Type declarations included in the Event module.

### Event.**Userdata**

```grain
type Userdata = Int64
```

User-provided value that may be attached to objects that is retained when
extracted from the implementation.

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

The time value of clock `SubscriptionClock.clock` has
reached timestamp `SubscriptionClock.timeout`.

```grain
FdRead
```

File descriptor `SubscriptionFdReadWrite.fileDescriptor` has data
available for reading. This event always triggers for regular files.

```grain
FdWrite
```

File descriptor `SubscriptionFdReadWrite.fileDescriptor` has capacity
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
  flags: List<EventRWFlags>,
}
```

The contents of an `Event` when its type is `EventType.FdRead` or
`EventType.FdWrite`.

Fields:

| name     | type                 | description                                           |
| -------- | -------------------- | ----------------------------------------------------- |
| `nbytes` | `Int64`              | The number of bytes available for reading or writing. |
| `flags`  | `List<EventRWFlags>` | The state of the file descriptor.                     |

### Event.**Event**

```grain
record Event {
  userdata: Userdata,
  error: Number,
  eventType: EventType,
  fdReadWrite: Option<EventFdReadWrite>,
}
```

An event that occurred.

Fields:

| name          | type                       | description                                                                                                                       |
| ------------- | -------------------------- | --------------------------------------------------------------------------------------------------------------------------------- |
| `userdata`    | `Userdata`                 | User-provided value that got attached to `Subscription.userdata`.                                                                 |
| `error`       | `Number`                   | If non-zero, an error that occurred while processing the subscription request.                                                    |
| `eventType`   | `EventType`                | The type of event that occurred.                                                                                                  |
| `fdReadWrite` | `Option<EventFdReadWrite>` | The contents of the event, if it is an `EventType.FdRead` or<br/>`EventType.FdWrite`. `EventType.Clock` events ignore this field. |

### Event.**SubClockFlags**

```grain
enum SubClockFlags {
  SubscriptionClockAbstime,
}
```

Flags determining how to interpret the timestamp provided in
`SubscriptionClock.timeout`.

Variants:

```grain
SubscriptionClockAbstime
```

If set, treat the timestamp provided in `SubscriptionClock.timeout` as an
absolute timestamp of clock `SubscriptionClock.clock`. If clear, treat the
timestamp relative to the current time value of that clock.

### Event.**SubscriptionClock**

```grain
record SubscriptionClock {
  clock: Time.Clock,
  timeout: Int64,
  precision: Int64,
  flags: List<SubClockFlags>,
}
```

The contents of a `Subscription` when its type is `EventType.Clock`.

Fields:

| name        | type                  | description                                                                                         |
| ----------- | --------------------- | --------------------------------------------------------------------------------------------------- |
| `clock`     | `Time.Clock`          | The clock against which to compare the timestamp.                                                   |
| `timeout`   | `Int64`               | The absolute or relative timestamp.                                                                 |
| `precision` | `Int64`               | The amount of time that the implementation may wait additionally<br/>to coalesce with other events. |
| `flags`     | `List<SubClockFlags>` | Flags specifying whether the timeout is absolute or relative.                                       |

### Event.**SubscriptionFdReadWrite**

```grain
record SubscriptionFdReadWrite {
  fileDescriptor: File.FileDescriptor,
}
```

The contents of a `Subscription` when its type is
`EventType.FdRead` or `EventType.FdWrite`.

Fields:

| name             | type                  | description                                                                         |
| ---------------- | --------------------- | ----------------------------------------------------------------------------------- |
| `fileDescriptor` | `File.FileDescriptor` | The file descriptor on which to wait for it to become ready for reading or writing. |

### Event.**SubscriptionContents**

```grain
enum SubscriptionContents {
  SubscriptionClock(SubscriptionClock),
  SubscriptionFdRead(SubscriptionFdReadWrite),
  SubscriptionFdWrite(SubscriptionFdReadWrite),
}
```

The type of event to subscribe to, and its contents.

Variants:

```grain
SubscriptionClock(SubscriptionClock)
```

Subscribes to an `EventType.Clock` event.

```grain
SubscriptionFdRead(SubscriptionFdReadWrite)
```

Subscribes to an `EventType.FdRead` event.

```grain
SubscriptionFdWrite(SubscriptionFdReadWrite)
```

Subscribes to an `EventType.FdWrite` event.

### Event.**Subscription**

```grain
record Subscription {
  userdata: Userdata,
  contents: SubscriptionContents,
}
```

Subscription to an event.

Fields:

| name       | type                   | description                                                                                                               |
| ---------- | ---------------------- | ------------------------------------------------------------------------------------------------------------------------- |
| `userdata` | `Userdata`             | User-provided value that is attached to the subscription in the<br/>implementation and returned through `Event.userdata`. |
| `contents` | `SubscriptionContents` | The type of the event to which to subscribe, and its contents.                                                            |

## Values

Functions and constants included in the Event module.

### Event.**pollOneoff**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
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
    userdata: 0L,
    contents: SubscriptionClock({
      clock: Time.Monotonic,
      timeout: 1_000_000_000L,
      precision: 1L,
      flags: [],
    }),
  },
]) // Sleeps for one second
```

