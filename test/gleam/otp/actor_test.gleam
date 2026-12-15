////
//// NOTE: Don't forget to update the moduledoc of gleam/otp/actor if you
//// change this file.
////

import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode
import gleam/erlang/atom.{type Atom}
import gleam/erlang/process.{type Pid, type Subject}
import gleam/function
import gleam/int
import gleam/otp/actor
import gleam/otp/system
import gleam/result
import gleam/string
import gleeunit/should

pub fn get_state_test() {
  let assert Ok(actor) =
    actor.new("Test state")
    |> actor.on_message(fn(_msg, state) { actor.continue(state) })
    |> actor.start

  actor.pid
  |> system.get_state
  |> should.equal(dynamic.string("Test state"))
}

@external(erlang, "sys", "get_status")
fn get_status(a: Pid) -> Dynamic

pub fn get_status_test() {
  let assert Ok(actor) =
    actor.new(Nil)
    |> actor.on_message(fn(_msg, state) { actor.continue(state) })
    |> actor.start

  actor.pid
  |> get_status
  // TODO: assert something about the response
}

pub fn failed_init_test() {
  actor.new_with_initialiser(100, fn(_) { Error("not enough wiggles") })
  |> actor.on_message(fn(state, _msg) { actor.continue(state) })
  |> actor.start
  |> result.is_error
  |> should.be_true
}

pub fn timed_out_init_test() {
  process.trap_exits(True)
  let exit_selector =
    process.new_selector()
    |> process.select_trapped_exits(function.identity)

  let result =
    actor.new_with_initialiser(1, fn(_) {
      process.sleep(100)
      panic as "should not be reached"
    })
    |> actor.on_message(fn(_state, _msg) { panic as "should not be reached" })
    |> actor.start

  // Check that the exit isn't unhandled: it should be handled by start.
  // Stop trapping exits before asserting, to avoid interfering with other tests.
  let exit = process.selector_receive(exit_selector, 10)
  process.trap_exits(False)

  result |> should.equal(Error(actor.InitTimeout))
  exit |> should.equal(Error(Nil))
}

pub fn suspend_resume_test() {
  let assert Ok(actor) =
    actor.new(0)
    |> actor.on_message(fn(iter, _msg) { actor.continue(iter + 1) })
    |> actor.start

  // Suspend process
  actor.pid
  |> system.suspend
  |> should.equal(Nil)

  // This normal message will not be handled yet so the state remains 0
  actor.send(actor.data, "hi")

  // System messages are still handled
  actor.pid
  |> system.get_state
  |> should.equal(dynamic.int(0))

  // Resume process
  actor.pid
  |> system.resume
  |> should.equal(Nil)

  // The queued regular message has been handled so the state has incremented
  actor.pid
  |> system.get_state
  |> should.equal(dynamic.int(1))
}

pub fn subject_test() {
  let assert Ok(actor) =
    actor.new("state 1")
    |> actor.on_message(fn(_state, msg) { actor.continue(msg) })
    |> actor.start

  actor.pid
  |> system.get_state()
  |> should.equal(dynamic.string("state 1"))

  actor.send(actor.data, "state 2")

  actor.pid
  |> system.get_state()
  |> should.equal(dynamic.string("state 2"))
}

pub fn unexpected_message_test() {
  // Quieten the logger
  logger_set_primary_config(atom.create("level"), atom.create("error"))

  let assert Ok(actor) =
    actor.new("state 1")
    |> actor.on_message(fn(_state, msg) { actor.continue(msg) })
    |> actor.start

  actor.pid
  |> system.get_state()
  |> should.equal(dynamic.string("state 1"))

  raw_send(actor.pid, "Unexpected message 1")
  actor.send(actor.data, "state 2")
  raw_send(actor.pid, "Unexpected message 2")

  actor.pid
  |> system.get_state()
  |> should.equal(dynamic.string("state 2"))
}

pub fn unexpected_message_handled_test() {
  let assert Ok(actor) =
    actor.new_with_initialiser(10, fn(_) {
      let selector =
        process.new_selector() |> process.select_other(function.identity)
      actor.initialised(dynamic.string("initial"))
      |> actor.selecting(selector)
      |> Ok
    })
    |> actor.on_message(fn(_state, msg) { actor.continue(msg) })
    |> actor.start

  raw_send(actor.pid, "Unexpected message 1")

  actor.pid
  |> system.get_state()
  |> should.equal(dynamic.string("Unexpected message 1"))
}

type ActorMessage {
  UserMessage(String)
  Unknown(Dynamic)
  SetStringSelector(
    reply: Subject(Subject(String)),
    mapper: fn(String) -> ActorMessage,
  )
  SetIntSelector(reply: Subject(Subject(Int)), mapper: fn(Int) -> ActorMessage)
  GetText(reply: Subject(String))
}

pub fn replace_selector_test() {
  let assert Ok(actor) =
    actor.new_with_initialiser(50, fn(_) {
      let subject = process.new_subject()
      let selector = process.new_selector() |> process.select(subject)
      actor.initialised(#(selector, "initial"))
      |> actor.returning(subject)
      |> actor.selecting(selector)
      |> Ok
    })
    |> actor.on_message(fn(state, msg) {
      case msg {
        UserMessage(string) ->
          actor.continue(#(state.0, "user message: " <> string))

        Unknown(val) ->
          actor.continue(#(
            state.0,
            "unknown message: " <> dynamic.classify(val),
          ))

        SetStringSelector(reply, mapper) -> {
          let #(subject, selector) = mapped_selector(state.0, mapper)
          process.send(reply, subject)
          actor.continue(state)
          |> actor.with_selector(selector)
        }

        SetIntSelector(reply, mapper) -> {
          let #(subject, selector) = mapped_selector(state.0, mapper)
          process.send(reply, subject)
          actor.continue(state)
          |> actor.with_selector(selector)
        }

        GetText(reply) -> {
          process.send(reply, state.1)
          actor.continue(state)
        }
      }
    })
    |> actor.start

  // Send initial user message to original subject
  process.send(actor.data, UserMessage("test 1"))
  // Check state
  process.call(actor.data, 50, GetText)
  |> should.equal("user message: test 1")

  // Get a new subject with string selector
  let str_subj =
    process.call(actor.data, 1000, SetStringSelector(_, UserMessage))
  // Send to new string subject
  process.send(str_subj, "test 2")
  // Check state
  process.call(actor.data, 50, GetText)
  |> should.equal("user message: test 2")

  // Get a new subject with int selector
  let int_subj =
    process.call(
      actor.data,
      1000,
      SetIntSelector(_, fn(n: Int) { UserMessage("test " <> int.to_string(n)) }),
    )
  // Send to new int subject
  process.send(int_subj, 3)
  // Check state
  process.call(actor.data, 50, GetText)
  |> should.equal("user message: test 3")

  // Try to send to old string subject
  process.send(str_subj, "test 4")
  // Check state
  process.call(actor.data, 50, GetText)
  |> should.equal("unknown message: Array")
}

pub fn abnormal_exit_can_be_trapped_test() {
  process.trap_exits(True)
  let exits =
    process.new_selector()
    |> process.select_trapped_exits(function.identity)

  // Make an actor exit with an abnormal reason
  let assert Ok(actor) =
    actor.new(Nil)
    |> actor.on_message(fn(_, _) { actor.continue(Nil) })
    |> actor.start
  process.send_abnormal_exit(actor.pid, "boo!")

  let trapped_reason = process.selector_receive(exits, 10)

  // Stop trapping exits, as otherwise other tests fail
  process.trap_exits(False)

  // The weird reason below is because of https://github.com/gleam-lang/erlang/issues/66
  trapped_reason
  |> should.equal(
    Ok(process.ExitMessage(actor.pid, process.Abnormal(dynamic.string("boo!")))),
  )
}

pub fn killed_exit_can_be_trapped_test() {
  process.trap_exits(True)
  let exits =
    process.new_selector()
    |> process.select_trapped_exits(function.identity)

  // Make an actor exit with a killed reason
  let assert Ok(actor) =
    actor.new(Nil)
    |> actor.on_message(fn(_, _) { actor.continue(Nil) })
    |> actor.start
  process.kill(actor.pid)

  let trapped_reason = process.selector_receive(exits, 10)

  // Stop trapping exits, as otherwise other tests fail
  process.trap_exits(False)

  trapped_reason
  |> should.equal(Ok(process.ExitMessage(actor.pid, process.Killed)))
}

pub fn abnormal_stop_exits_linked_test() {
  process.trap_exits(True)
  let exits =
    process.new_selector()
    |> process.select_trapped_exits(function.identity)

  // Make an actor exit with an abnormal reason
  let assert Ok(actor) =
    actor.new(Nil)
    |> actor.on_message(fn(_, _) { actor.stop_abnormal("wibble") })
    |> actor.start

  process.send(actor.data, "okay")

  let trapped_reason = process.selector_receive(exits, 10)

  // Stop trapping exits, as otherwise other tests fail
  process.trap_exits(False)

  trapped_reason
  |> should.equal(
    Ok(process.ExitMessage(
      actor.pid,
      process.Abnormal(dynamic.string("wibble")),
    )),
  )
}

fn mapped_selector(
  selector: process.Selector(ActorMessage),
  mapper: fn(a) -> ActorMessage,
) {
  let subject = process.new_subject()

  let selector =
    selector
    |> process.select_map(subject, mapper)
    // Always create a selector that catches unknown messages
    |> process.select_other(Unknown)

  #(subject, selector)
}

@external(erlang, "erlang", "send")
fn raw_send(a: Pid, b: anything) -> anything

@external(erlang, "logger", "set_primary_config")
fn logger_set_primary_config(a: Atom, b: Atom) -> Nil

pub fn named_new_test() {
  let name = process.new_name("my_actor")
  let assert Ok(actor) =
    actor.new(0)
    |> actor.named(name)
    |> actor.on_message(fn(rename, message) {
      actor.send(message, rename)
      actor.continue(rename + 1)
    })
    |> actor.start

  // It's alive! (and registered)
  process.named(name)
  |> should.be_ok
  |> should.equal(actor.pid)

  // We can call the process using a new subject made with the name
  let subject = process.named_subject(name)
  actor.call(subject, 10, function.identity)
  |> should.equal(0)

  // We can call the process using the returned subject
  actor.call(actor.data, 10, function.identity)
  |> should.equal(1)
}

pub fn named_new_with_initialiser_test() {
  let name = process.new_name("my_actor")
  let assert Ok(actor) =
    actor.new_with_initialiser(50, fn(subject) {
      actor.initialised(0)
      |> actor.returning(subject)
      |> Ok
    })
    |> actor.on_message(fn(rename, message) {
      actor.send(message, rename)
      actor.continue(rename + 1)
    })
    |> actor.named(name)
    |> actor.start

  // It's alive! (and registered)
  process.named(name)
  |> should.be_ok
  |> should.equal(actor.pid)

  // We can call the process using a new subject made with the name
  let subject = process.named_subject(name)
  actor.call(subject, 10, function.identity)
  |> should.equal(0)

  // We can call the process using the returned subject
  actor.call(actor.data, 10, function.identity)
  |> should.equal(1)
}

pub fn new_with_initialiser_custom_selector_test() {
  let parent_subject = process.new_subject()

  let assert Ok(actor) =
    actor.new_with_initialiser(50, fn(subject1) {
      let subject2 = process.new_subject()
      let selector =
        process.new_selector()
        |> process.select_map(subject2, fn(message) {
          "subject2: " <> string.inspect(message)
        })
        |> process.select_other(fn(message) {
          "not selected: " <> string.inspect(message)
        })
      actor.initialised(Nil)
      |> actor.returning(#(subject1, subject2))
      |> actor.selecting(selector)
      |> Ok
    })
    |> actor.on_message(fn(state, message) {
      actor.send(parent_subject, message)
      actor.continue(state)
    })
    |> actor.start

  // There is a custom selector provided by the intialiser, and it didn't
  // select for the default subject, so messages to that one do not get
  // selected. Here that is shown by it going to the `select_other` catch-all
  // handler.
  actor.send(actor.data.0, "Hello!")
  let assert Ok("not selected: " <> _) = process.receive(parent_subject, 10)
  let assert Error(Nil) = process.receive(parent_subject, 10)

  // The subject that was added to the selector does get selected for.
  actor.send(actor.data.1, "Hi!")
  let assert Ok("subject2: \"Hi!\"" <> _) = process.receive(parent_subject, 10)
  let assert Error(Nil) = process.receive(parent_subject, 10)
}

@external(erlang, "sys", "install")
fn install_debug_function(
  pid: Pid,
  func_spec: #(
    fn(Subject(Dynamic), Dynamic, Dynamic) -> Subject(Dynamic),
    Subject(#(atom.Atom, Int)),
  ),
) -> Dynamic

@external(erlang, "sys", "remove")
fn remove_debug_function(
  pid: Pid,
  callback: fn(Subject(Dynamic), Dynamic, Dynamic) -> Subject(Dynamic),
) -> Dynamic

fn forward_debug_event(
  events: Subject(Dynamic),
  event: Dynamic,
  _process_state: Dynamic,
) -> Subject(Dynamic) {
  process.send(events, event)
  events
}

pub fn debug_install_test() {
  let assert Ok(actor) =
    actor.new(1)
    |> actor.on_message(fn(message, state) { actor.continue(state + message) })
    |> actor.start

  let events = process.new_subject()

  install_debug_function(actor.pid, #(forward_debug_event, events))

  // Send a message to the actor.
  actor.send(actor.data, 2)

  // Check the incoming-message event.
  assert Ok(#(atom.create("in"), 2)) == process.receive(events, 1000)

  // Check the resulting-state event.
  assert Ok(#(atom.create("noreply"), 3)) == process.receive(events, 1000)

  // Verify the actor really updated its state.
  assert system.get_state(actor.pid) == dynamic.int(3)
}

pub fn debug_remove_test() {
  let assert Ok(actor) =
    actor.new(1)
    |> actor.on_message(fn(message, state) { actor.continue(state + message) })
    |> actor.start

  let events = process.new_subject()

  install_debug_function(actor.pid, #(forward_debug_event, events))

  actor.send(actor.data, 2)

  // Consume both events from the first message.
  assert Ok(#(atom.create("in"), 2)) == process.receive(events, 1000)
  assert Ok(#(atom.create("noreply"), 3)) == process.receive(events, 1000)

  // Remove the installed callback.
  remove_debug_function(actor.pid, forward_debug_event)

  // Send another message.
  actor.send(actor.data, 4)

  // A system request acts as a barrier: the actor must have processed
  // the preceding message before get_state returns.
  assert system.get_state(actor.pid) == dynamic.int(7)

  // No debug events should have been delivered.
  let assert Error(Nil) = process.receive(events, 1000)
}

@external(erlang, "sys", "log")
fn sys_log(pid: process.Pid, flag: dynamic.Dynamic) -> dynamic.Dynamic

pub fn debug_logging_test() {
  // Start an actor whose state is an integer.
  let assert Ok(actor) =
    actor.new(0)
    |> actor.on_message(fn(message, state) { actor.continue(state + message) })
    |> actor.start

  // Enable OTP's built-in event logging.
  let enable_result = sys_log(actor.pid, dynamic.bool(True))
  assert Ok(atom.create("ok")) == decode.run(enable_result, atom.decoder())

  // Send a message to the actor.
  actor.send(actor.data, 5)

  // Retrieve the debug log.
  // sys:log(get) is a system-message request, so it waits
  // until the preceding message has been handled.
  let log_result = sys_log(actor.pid, atom.to_dynamic(atom.create("get")))

  // The result should be {ok, Events}.
  assert Ok([#(atom.create("in"), 5), #(atom.create("noreply"), 5)])
    == decode.run(
      log_result,
      decode.at(
        [1],
        decode.list(of: {
          use atom <- decode.subfield([0], atom.decoder())
          use value <- decode.subfield([1], decode.int)
          decode.success(#(atom, value))
        }),
      ),
    )

  let disable_result = sys_log(actor.pid, dynamic.bool(False))
  assert Ok(atom.create("ok")) == decode.run(disable_result, atom.decoder())
}
