# Fleetholm project instructions

Author: Carter Schonwald

Build a Haskell rearchitecture of Klipper's host-side controller. MCU firmware
is outside the rearchitecture's scope.

Every analogue of the internal data structures, algorithms, and APIs must receive
Carter's explicit approval before it is finalized. Competing API designs and
executable bake-offs are welcome. A successful build or experiment is evidence,
not design approval.

C FFI bindings and cbits are permitted. Their use does not settle which host
components will eventually be implemented in Haskell.

Use Carter's canonical .agent preferences and design standard. On this Windows
machine, use native Windows tools. Do not use Git worktrees without explicit
authorization for the concrete task.

The initial executable is only a build scaffold, not a controller implementation.
