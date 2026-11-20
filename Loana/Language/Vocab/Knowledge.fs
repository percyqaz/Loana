namespace Loana.Language

type Knowledge<'T> =
    | Unknown
    | KnownNothing
    | KnownValue of 'T
