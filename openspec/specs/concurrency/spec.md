# concurrency Specification

## Purpose

Lets OwO programs spawn lightweight concurrent tasks that run in parallel across CPU cores and communicate through channels.

## Requirements

### Requirement: Task spawning

`YEET name(args)! owo` SHALL spawn a concurrent task executing the named call with arguments evaluated left to right on the spawning task. The program SHALL wait for all spawned tasks before exiting. An uncaught runtime error in any task SHALL terminate the program with nonzero exit and that task's source location on stderr.

#### Scenario: Wait for spawned work and capture arguments

- **WHEN** a loop executes `YEET emit(ch, i)! owo` over `[1, 2, 3]`
- **THEN** each spawned task receives its captured value and completes before program exit

#### Scenario: Error propagation from spawned task

- **WHEN** a spawned task executes `1 dividid 0`
- **THEN** the process exits nonzero and prints the division source location on stderr

### Requirement: Multi-domain parallel execution

The runtime scheduler SHALL distribute runnable tasks across multiple OS domains up to `OWO_PROCS` (defaulting to the host's recommended domain count), enabling parallel execution of CPU-bound tasks. Shared globals, objects, channels, stdout, and stdin SHALL remain safe under parallel access.

#### Scenario: Parallel tasks run on distinct domains

- **WHEN** multiple CPU-bound tasks are spawned with `OWO_PROCS` greater than 1
- **THEN** the scheduler executes runnable tasks simultaneously across multiple domains without corrupting shared objects or globals

### Requirement: Unbuffered and buffered channels

`chan()` SHALL create an unbuffered channel and `chan(capacity)` SHALL create a buffered channel for non-negative integer capacity. `send(ch, value)` SHALL block when unbuffered with no receiver or when the buffer is full. `recv(ch)` SHALL block until a value arrives or the channel closes.

#### Scenario: Buffered channel FIFO delivery

- **WHEN** a task sends `10`, `20`, and `30` to a channel of capacity 2 and another receives them
- **THEN** the values are received in order `10`, `20`, `30`

#### Scenario: Deadlock detection

- **WHEN** all live tasks are blocked on channel operations with no pending OS input
- **THEN** execution fails with a nonzero exit and reports `deadlock: all goroutines are asleep`

### Requirement: Channel closing and value semantics

`close(ch)` SHALL wake blocked receivers with `None` and blocked senders with a runtime error. Draining a closed buffered channel SHALL yield remaining values before returning `None`. Sending to or closing an already-closed channel SHALL fail at runtime. Channels SHALL be truthy, compare by identity, and format as `<channel>`.

#### Scenario: Drain closed buffered channel

- **WHEN** `"a"` and `"b"` are sent to a buffered channel and the channel is closed
- **THEN** successive `recv` calls return `"a"`, `"b"`, and then `None`

#### Scenario: Send on closed channel

- **WHEN** a task calls `send` on a closed channel
- **THEN** execution fails with `send on closed channel`

### Requirement: Mutual exclusion

`mutex()` SHALL create an unlocked mutex. `lock(m)` SHALL acquire it, suspending the calling task (without blocking its OS domain) while another task holds it. `unlock(m)` SHALL release the mutex and wake the next waiting task in FIFO order, or fail with `unlock of unlocked mutex` if not locked. Mutexes SHALL be truthy, compare by identity, and format as `<mutex>`.

#### Scenario: Mutex protects concurrent counter updates

- **WHEN** multiple parallel tasks increment a shared counter inside `lock(m)` and `unlock(m)`
- **THEN** no increments are lost and the final count matches the total number of increments

#### Scenario: Unlocking an unlocked mutex fails

- **WHEN** a task calls `unlock` on an unlocked mutex
- **THEN** execution fails with `unlock of unlocked mutex`

#### Scenario: Self-deadlock is detected

- **WHEN** the sole runnable task calls `lock` twice on the same mutex without unlocking
- **THEN** execution fails with `deadlock: all goroutines are asleep`
