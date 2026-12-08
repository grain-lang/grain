---
title: Socket
---

@module Socket: Utilities for handling server sockets

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
from "@std/wasi/socket" include Socket
```

## Types

Type declarations included in the Socket module.

### Socket.**SockFlags**

```grain
enum SockFlags {
  Append,
  DSync,
  NonBlock,
  RSync,
  Sync,
}
```

File descriptor flags to apply to the accepted socket in `socketAccept`.

Variants:

```grain
Append
```

Append writes to the end of the file. This flag generally does not apply to sockets.

```grain
DSync
```

Complete writes after synchronizing file data. This flag generally does not apply to sockets.

```grain
NonBlock
```

Make socket operations return immediately when they would otherwise block.

```grain
RSync
```

Synchronize read operations. This flag generally does not apply to sockets.

```grain
Sync
```

Complete writes after synchronizing file data and metadata. This flag generally does not apply to sockets.

### Socket.**RiFlags**

```grain
enum RiFlags {
  Peek,
  WaitAll,
}
```

Input flags passed to `sock_recv` by `socketReceive`.

Variants:

```grain
Peek
```

Return received data without removing it from the socket's receive queue.

```grain
WaitAll
```

For byte-stream sockets, wait until the requested amount of data is available or the peer closes.

### Socket.**RoFlags**

```grain
enum RoFlags {
  DataTruncated,
}
```

Output flags returned by `sock_recv` through `socketReceive`.

Variants:

```grain
DataTruncated
```

The received message was truncated because it exceeded the supplied buffer.

### Socket.**SdFlags**

```grain
enum SdFlags {
  Rd,
  Wr,
}
```

Directions to disable during socket shutdown in `socketClose`.

Variants:

```grain
Rd
```

Disable further receive operations.

```grain
Wr
```

Disable further send operations.

## Values

Functions and constants included in the Socket module.

### Socket.**socketAccept**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
socketAccept:
  (sock: File.FileDescriptor, ?flags: List<SockFlags>) =>
   Result<File.FileDescriptor, Exception>
```

Accepts a new incoming client connection on the specified socket file descriptor.

Parameters:

| param    | type                  | description                                                          |
| -------- | --------------------- | -------------------------------------------------------------------- |
| `sock`   | `File.FileDescriptor` | The file descriptor of the listening socket                          |
| `?flags` | `List<SockFlags>`     | Flags to apply to the accepted socket; defaults to blocking behavior |

Returns:

| type                                     | description                                                                                                |
| ---------------------------------------- | ---------------------------------------------------------------------------------------------------------- |
| `Result<File.FileDescriptor, Exception>` | `Ok(FileDescriptor)` with the new client file descriptor on success, or `Err(Wasi.SystemError)` on failure |

### Socket.**socketSend**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
socketSend:
  (sock: File.FileDescriptor, payload: Bytes) => Result<Number, Exception>
```

Sends the provided message to the client connected to the specified socket file descriptor.

Parameters:

| param     | type                  | description                                                    |
| --------- | --------------------- | -------------------------------------------------------------- |
| `sock`    | `File.FileDescriptor` | The client file descriptor, opened and returned by sock_accept |
| `payload` | `Bytes`               | The payload to send to the client                              |

Returns:

| type                        | description                                                                                                                   |
| --------------------------- | ----------------------------------------------------------------------------------------------------------------------------- |
| `Result<Number, Exception>` | `Ok(Number)` with the number of bytes written, which may be less than the payload size, or `Err(Wasi.SystemError)` on failure |

### Socket.**socketReceive**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
socketReceive:
  (sock: File.FileDescriptor, maxPayloadSize: Number, ?flags: List<RiFlags>) =>
   Result<(Bytes, Number, List<RoFlags>), Exception>
```

Receives data from the client connected to the specified socket file descriptor.

Parameters:

| param            | type                  | description                                                     |
| ---------------- | --------------------- | --------------------------------------------------------------- |
| `sock`           | `File.FileDescriptor` | The client file descriptor, opened and returned by sock_accept  |
| `maxPayloadSize` | `Number`              | The maximum number of bytes to read from the client             |
| `?flags`         | `List<RiFlags>`       | Receive flags such as `WaitAll` or `Peek`; defaults to no flags |

Returns:

| type                                                | description                                                                                                                               |
| --------------------------------------------------- | ----------------------------------------------------------------------------------------------------------------------------------------- |
| `Result<(Bytes, Number, List<RoFlags>), Exception>` | `Ok((Bytes, Number, [RoFlags]))` with the payload, bytes read, and receive output flags on success, or `Err(Wasi.SystemError)` on failure |

### Socket.**socketClose**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
socketClose:
  (sock: File.FileDescriptor, ?flags: List<SdFlags>) =>
   Result<Void, Exception>
```

Closes the specified socket file descriptor, shutting down the connection and releasing associated resources.

Parameters:

| param    | type                  | description                                                    |
| -------- | --------------------- | -------------------------------------------------------------- |
| `sock`   | `File.FileDescriptor` | The file descriptor of the socket to close                     |
| `?flags` | `List<SdFlags>`       | Directions to shut down before closing; defaults to `[Rd, Wr]` |

