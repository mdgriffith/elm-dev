# Stateful effect interpretation

`App.app` now requires:

```elm
toCmd :
    App.Stores.Stores
    -> App.CmdOptions rootMsg
    -> model
    -> Effect.Effect (App.Msg rootMsg)
    -> ( model, Cmd (App.Msg rootMsg) )
```

This is a breaking change; there is no legacy configuration entry point.
Regenerate `App.elm` and migrate your application's customizable `Main.elm`.
For an unchanged, stateless interpreter, return `( model, existingCommand )`
instead of just `existingCommand`. The lower-level `Effect.toCmd` still returns
only a command.

Fresh applications include these changes. Regeneration does not overwrite
existing customizable modules.

## Batches

Handle `Effect.Batch` in your root interpreter before delegating to
`Effect.toCmd`. Interpret each child with the model returned by the previous
child, including nested batches:

```elm
Effect.Batch effects ->
    let
        step nextEffect ( currentModel, commands ) =
            let
                ( nextModel, command ) =
                    toCmd stores options currentModel nextEffect
            in
            ( nextModel, command :: commands )

        ( finalModel, reversedCommands ) =
            List.foldl step ( model, [] ) effects
    in
    ( finalModel, Cmd.batch (List.reverse reversedCommands) )
```

The framework retains the returned root model during initialization and after
every update, preserving its page, store, navigation, and cache state. This lets
an interpreter register a pending callback before returning a request command.
Keep domain decisions in `update`; interpreter model changes are for service
bookkeeping. Interpretation order is deterministic; `Cmd.batch` does not promise
command execution or response order.

## Root callbacks

`App.toRootMsg : rootMsg -> App.Msg rootMsg` wraps a root message using the
framework's private `Global` constructor. Use it when creating a callback inside
the interpreter:

```elm
Effect.toCmd options httpTarget
    (Effect.sendMsg (App.toRootMsg RequestCompleted))
```

Wrapping alone does not dispatch anything. When a command later emits the wrapped
message, it goes through the normal root `update`. No other framework message
constructors are exposed.

Run the isolated runtime regression tests with `npm run test-stateful-effects`
(requires Node and `elm`).
