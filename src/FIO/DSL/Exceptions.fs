namespace FIO.DSL

open System

/// The reason a fiber was interrupted.
type InterruptionCause =
    /// The fiber was interrupted because its parent fiber's scope closed: the parent finished or was interrupted.
    | ParentInterrupted of parentFiberId: Guid
    /// The fiber was interrupted by an explicit interrupt request.
    | ExplicitInterrupt
    /// The fiber was interrupted because an argument was invalid.
    | InvalidArgument of argumentName: string * reason: string
    /// The fiber was interrupted because a resource was exhausted.
    | ResourceExhaustion of reason: string
    /// The fiber died because user code threw an exception that could not be reported as a typed error.
    | Defect of ex: exn

    override this.ToString() : string =
        match this with
        | ParentInterrupted id -> $"ParentInterrupted ({id})"
        | ExplicitInterrupt -> "ExplicitInterrupt"
        | InvalidArgument(arg, reason) -> $"InvalidArgument ({arg}: {reason})"
        | ResourceExhaustion reason -> $"ResourceExhaustion ({reason})"
        | Defect ex -> $"Defect ({ex.GetType().Name}: {ex.Message})"

/// Describes a fiber's interruption: the interrupted fiber's id, the cause, and a message. An Interrupted result
/// carries it; do not throw it or fail with it yourself, because an error of this type is read as an interruption.
exception FiberInterruptedException of fiberId: Guid * cause: InterruptionCause * message: string with

    /// The fiber's id, the cause and the message, as one line.
    override this.Message =
        $"Fiber {this.fiberId} interrupted. Cause: {this.cause}. Message: {this.message}"
