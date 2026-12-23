namespace FIO.WebSockets

open System
open System.Text.Json
open System.Net.WebSockets

/// The status a close frame carries: System.Net.WebSockets.WebSocketCloseStatus under this package's name, so that code
/// need not open System.Net.WebSockets, whose WebSocket would hide this package's.
type WebSocketCloseStatus = System.Net.WebSockets.WebSocketCloseStatus

/// The state of a connection: System.Net.WebSockets.WebSocketState under this package's name.
type WebSocketState = System.Net.WebSockets.WebSocketState

/// Configuration for a WebSocket connection.
type WebSocketConfig =
    {
        /// The receive buffer size, in bytes.
        ReceiveBufferSize: int
        /// The maximum message size, in bytes.
        MaxMessageSize: int64
        /// The send timeout, in milliseconds, counted from the call; 0 or less waits indefinitely. A send that times out
        /// while in flight aborts the connection.
        SendTimeout: int
        /// The receive timeout for a whole message, in milliseconds, counted from the call; 0 or less waits indefinitely.
        /// A receive that times out while in flight aborts the connection.
        ReceiveTimeout: int
        /// How long, in milliseconds, a shutting-down server gives handlers before it interrupts them and ends their
        /// connections; 0 or less waits indefinitely. Their finalizers still run to their end.
        ShutdownTimeout: int
        /// The most connections serve and acceptLoop keep open at once, answering 503 to further requests; 0 or less means no limit.
        MaxConnections: int
    }

[<RequireQualifiedAccess>]
module WebSocketConfig =

    /// The default configuration: 4 KB receive buffer, 1 MB message limit, 30 s send timeout, no receive timeout, 10 s shutdown.
    let defaultConfig: WebSocketConfig =
        {
            ReceiveBufferSize = 4096
            MaxMessageSize = 1_048_576L
            SendTimeout = 30_000
            ReceiveTimeout = 0
            ShutdownTimeout = 10_000
            MaxConnections = 0
        }

    /// Sets the receive buffer size on a configuration.
    let withReceiveBufferSize (size: int) (config: WebSocketConfig) : WebSocketConfig =
        { config with ReceiveBufferSize = size }

    /// Sets the maximum message size on a configuration.
    let withMaxMessageSize (size: int64) (config: WebSocketConfig) : WebSocketConfig =
        { config with MaxMessageSize = size }

    /// Sets the send timeout on a configuration.
    let withSendTimeout (timeout: int) (config: WebSocketConfig) : WebSocketConfig =
        { config with SendTimeout = timeout }

    /// Sets the receive timeout on a configuration.
    let withReceiveTimeout (timeout: int) (config: WebSocketConfig) : WebSocketConfig =
        { config with ReceiveTimeout = timeout }

    /// Sets the shutdown timeout on a configuration.
    let withShutdownTimeout (timeout: int) (config: WebSocketConfig) : WebSocketConfig =
        { config with
            ShutdownTimeout = timeout
        }

    /// Sets the most connections serve and acceptLoop keep open at once; 0 or less means no limit.
    let withMaxConnections (limit: int) (config: WebSocketConfig) : WebSocketConfig =
        { config with MaxConnections = limit }

/// A whole WebSocket message, text or binary, however many frames it arrived in, or a close frame.
type WebSocketFrame =
    /// A UTF-8 text message.
    | Text of string
    /// A binary message.
    | Binary of byte[]
    /// A close frame carrying a status and reason.
    | Close of WebSocketCloseStatus * string

/// A message received from a WebSocket: either a frame or a closed-connection signal.
type WebSocketMessage =
    /// A received frame.
    | Frame of WebSocketFrame
    /// The peer sent a close frame, to close the connection or to answer this side's close, with its status and reason.
    | ConnectionClosed of WebSocketCloseStatus option * string

/// The outcome of receiving with a codec: a decoded message, an undecodable frame, or a closed connection.
type ReceiveOutcome<'A> =
    /// A message the codec decoded.
    | Received of message: 'A
    /// A frame the codec could not decode, with the reason.
    | Undecodable of reason: string
    /// The connection is closed, by the peer, cleanly or not, or by this side, with a description.
    | Disconnected of reason: string

/// An error produced by a WebSocket operation.
type WsError =
    /// Establishing the connection failed.
    | ConnectionFailed of string
    /// Sending a frame failed.
    | SendFailed of string
    /// Receiving a frame failed.
    | ReceiveFailed of string
    /// A message exceeded the configured maximum size.
    | MessageTooLarge of actual: int64 * max: int64
    /// The operation timed out.
    | TimeoutError of string
    /// Encoding or decoding a value failed.
    | CodecError of string
    /// The connection was closed.
    | Closed of string
    /// An otherwise-unclassified error.
    | GeneralError of string

    override this.ToString() : string =
        match this with
        | ConnectionFailed message -> $"Connection failed: {message}"
        | SendFailed message -> $"Send failed: {message}"
        | ReceiveFailed message -> $"Receive failed: {message}"
        | MessageTooLarge(actual, max) -> $"Message size {actual} exceeds maximum {max}"
        | TimeoutError message -> $"Timeout: {message}"
        | CodecError message -> $"Codec error: {message}"
        | Closed message -> $"Connection closed: {message}"
        | GeneralError message -> $"WebSocket error: {message}"

[<RequireQualifiedAccess>]
module WsError =

    /// Classifies an exception as a WebSocket error, giving timeouts, JSON failures and a prematurely closed connection their own case.
    let fromException (ex: exn) : WsError =
        match ex with
        | :? TimeoutException as ex -> TimeoutError ex.Message
        | :? JsonException as ex -> CodecError ex.Message
        | :? WebSocketException as ex when ex.WebSocketErrorCode = WebSocketError.ConnectionClosedPrematurely ->
            Closed ex.Message
        | _ -> GeneralError ex.Message

    let internal receiveFailed (ex: exn) =
        match fromException ex with
        | GeneralError message -> ReceiveFailed message
        | error -> error

    let internal sendFailed (ex: exn) =
        match fromException ex with
        | GeneralError message -> SendFailed message
        | error -> error

    let internal connectionFailed (ex: exn) =
        match fromException ex with
        | GeneralError message -> ConnectionFailed message
        | error -> error

    let internal codecError (ex: exn) = CodecError ex.Message

    let internal describeClose (status: WebSocketCloseStatus option) (description: string) =
        let statusText =
            match status with
            | Some status -> string status
            | None -> "no status"

        if String.IsNullOrEmpty description then
            $"Received a close frame ({statusText})"
        else
            $"Received a close frame ({statusText}): {description}"

    /// Converts a WebSocket error back into an exception.
    let toException (error: WsError) : exn =
        match error with
        | TimeoutError message -> TimeoutException message
        | GeneralError message -> WebSocketException message
        | _ -> Exception(error.ToString())
