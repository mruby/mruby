/*
** process_spawn_hal_features.h - what the Windows port of
** mruby-process-spawn implements
**
** See Copyright Notice in mruby.h
*/

#ifndef MRUBY_PROCESS_SPAWN_HAL_FEATURES_H
#define MRUBY_PROCESS_SPAWN_HAL_FEATURES_H

/* No spawn yet.  CreateProcess() would start the child, but mruby-process
   declares no wait on Windows, so nothing could wait for it. */

#endif /* MRUBY_PROCESS_SPAWN_HAL_FEATURES_H */
