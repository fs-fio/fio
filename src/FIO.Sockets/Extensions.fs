namespace FIO.Sockets

open FIO.DSL

open System.Text.Json

module SocketExtensions =

    type Socket with

        /// Sends a value as JSON over this socket, optionally using the given serializer options.
        member this.SendJson<'A>(value: 'A, ?options) : FIO<unit, SocketError> =
            fio {
                let opts = defaultArg options JsonSerializerOptions.Default
                let codec = Codec.jsonWithOptions<'A> opts
                do! this.Send(codec, value)
            }

        /// Receives the bytes that have arrived, up to maxBytes, as one JSON value, optionally using the given serializer
        /// options; with no message boundaries, a value split across receives, or joined to the next, fails to decode.
        member this.ReceiveJson<'A>(maxBytes: int, ?options) : FIO<'A, SocketError> =
            fio {
                let opts = defaultArg options JsonSerializerOptions.Default
                let codec = Codec.jsonWithOptions<'A> opts
                return! this.Receive(codec, maxBytes)
            }

        /// Sends a value as a newline-terminated JSON message, optionally using the given serializer options.
        member this.SendJsonLine<'A>(value: 'A, ?options) : FIO<unit, SocketError> =
            fio {
                let codec = Codec.jsonLine<'A> options
                do! this.Send(codec, value)
            }

        /// Receives a newline-terminated JSON value, optionally using the given serializer options; maxBytes bounds the
        /// line, newline included.
        member this.ReceiveJsonLine<'A>(maxBytes: int, ?options) : FIO<'A, SocketError> =
            fio {
                let codec = Codec.jsonLine<'A> options
                let! line = this.ReceiveLine maxBytes
                return! codec.Decode(System.Text.Encoding.UTF8.GetBytes line)
            }
