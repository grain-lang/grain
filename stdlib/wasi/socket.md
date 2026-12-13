---
title: Socket
---

@module Socket: Utilities for handling server sockets

Warning:
This module is based on the WASI Preview 1 socket API, which never saw widespread adoption.
Use of this module is at your own risk. All operations will fail when run using the
standard Grain cli.

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
from "@std/wasi/socket" include Socket
```

## Types

Type declarations included in the Socket module.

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

### Socket.**sockAccept**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
sockAccept:
  (sock: File.FileDescriptor, ?flags: List<File.FdFlag>) =>
   Result<File.FileDescriptor, Exception>
```

Accepts a new incoming client connection on the specified socket file descriptor.

Parameters:

| param    | type                  | description                                                          |
| -------- | --------------------- | -------------------------------------------------------------------- |
| `sock`   | `File.FileDescriptor` | The file descriptor of the listening socket                          |
| `?flags` | `List<File.FdFlag>`   | Flags to apply to the accepted socket; defaults to blocking behavior |

Returns:

| type                                     | description                                                                                                |
| ---------------------------------------- | ---------------------------------------------------------------------------------------------------------- |
| `Result<File.FileDescriptor, Exception>` | `Ok(FileDescriptor)` with the new client file descriptor on success, or `Err(Wasi.SystemError)` on failure |

### Socket.**sockSend**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
sockSend:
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

### Socket.**sockRecv**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
sockRecv:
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

### Socket.**sockShutdown**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
sockShutdown:
  (sock: File.FileDescriptor, ?flags: List<SdFlags>) =>
   Result<Void, Exception>
```

Shuts down the specified socket file descriptor, disabling further send and/or receive operations.

This function does not close the socket, it only disables the specified directions.
You should call `File.fdClose` after shutting down the socket to release the file descriptor.

Parameters:

| param    | type                  | description                                                    |
| -------- | --------------------- | -------------------------------------------------------------- |
| `sock`   | `File.FileDescriptor` | The file descriptor of the socket to close                     |
| `?flags` | `List<SdFlags>`       | Directions to shut down before closing; defaults to `[Rd, Wr]` |

Examples:

```grain
let sock = Socket.sockAccept(listeningSock)
Socket.sockShutdown(sock, [Rd, Wr])
File.fdClose(sock)
```

