! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>

!> author: John S. Urban
! date: 2026-02-04
! summary: Fortran interfaces to C functions of the operating system
!
! This module declares Fortran interfaces to C functions of the C
! library and to small C wrappers. The interfaces use `ISO_C_BINDING`.
! They give access to processes, signals, memory, files, users, groups
! and environment variables.
!
! The module is based on the project `M_system` by Urban Jost, at
! https://github.com/urbanjost/M_system. EASIFEM renamed it and split it
! into a module and submodules.
!
! A system call talks to the operating system directly. It is slower than
! a normal function call, and it can block the program until it finishes.
!
! @note
! Always check the return value of a system call.
! @endnote
!
! Functions with the prefix `System_` call C functions of the same
! purpose. Functions with the prefix `C_` call the C library or a C
! wrapper. Text passed to C usually must end with `C_NULL_CHAR`.
!
! See also: [[SystemSignal_Method]]

MODULE SystemInterface
USE ISO_C_BINDING, ONLY: C_INT, C_SIZE_T, C_INTPTR_T, C_LONG, C_FLOAT
USE ISO_C_BINDING, ONLY: C_LONG_LONG, C_PTR, C_FUNPTR, C_CHAR, C_LONG
IMPLICIT NONE

PRIVATE
PUBLIC :: System_Alarm
PUBLIC :: System_Calloc
PUBLIC :: System_Memcpy
PUBLIC :: System_Free
PUBLIC :: System_Malloc
PUBLIC :: System_Realloc
PUBLIC :: System_Time
PUBLIC :: System_Srand
PUBLIC :: System_Kill
PUBLIC :: System_Errno
PUBLIC :: System_Geteuid
PUBLIC :: System_Getuid
PUBLIC :: System_Getegid
PUBLIC :: System_Getgid
PUBLIC :: System_Setsid
PUBLIC :: System_Getsid
PUBLIC :: System_Getpid
PUBLIC :: System_Getppid
PUBLIC :: System_Umask
PUBLIC :: System_Rand
PUBLIC :: System_Initenv

PUBLIC :: C_Clock
PUBLIC :: C_Flush
PUBLIC :: C_Signal
PUBLIC :: C_Access
PUBLIC :: C_Utime
PUBLIC :: C_RealPath
PUBLIC :: C_Issock
PUBLIC :: C_Time
PUBLIC :: C_Chown
PUBLIC :: C_Link
PUBLIC :: C_Unlink
PUBLIC :: C_Chdir
PUBLIC :: C_Remove
PUBLIC :: C_Rename
PUBLIC :: C_Chmod
PUBLIC :: C_Setenv
PUBLIC :: C_Unsetenv
PUBLIC :: C_Readenv
PUBLIC :: C_Putenv
PUBLIC :: C_Isfifo
PUBLIC :: C_Ischr
PUBLIC :: C_Isreg
PUBLIC :: C_Islnk
PUBLIC :: C_Isblk
PUBLIC :: C_Isdir
PUBLIC :: C_CPU_Time
PUBLIC :: C_Perror
PUBLIC :: C_Uname
PUBLIC :: C_Gethostname
PUBLIC :: C_Getlogin
PUBLIC :: C_Perm
PUBLIC :: C_Getgrgid
PUBLIC :: C_Getpwuid
PUBLIC :: C_Stat

!----------------------------------------------------------------------------
!                                                               System_Alarm
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Schedules a `SIGALRM` signal after a number of seconds
!
! Asks the system to send the signal `SIGALRM` to the calling process
! after `seconds` seconds. This calls the C function `alarm`.
!
! A new call replaces any earlier alarm. If `seconds` is 0, the call
! cancels the pending alarm.
!
! The function returns the seconds left on the earlier alarm. It
! returns 0 if no alarm was pending.
!
! Returns:
!   `System_Alarm` : `INTEGER(C_INT)` - seconds left on the earlier alarm
!
! Examples
!
! - [test 1](|base|System/examples/System_Alarm_test_1.F90)
!
! See also: [[System_Kill]]

INTERFACE
  FUNCTION System_Alarm(seconds) BIND(c, name="alarm")
    IMPORT :: C_INT
    INTEGER(kind=C_INT), VALUE :: seconds
    !! number of seconds until the signal; 0 cancels the alarm
    INTEGER(kind=C_INT) :: System_Alarm
    !! seconds left on the earlier alarm, or 0
  END FUNCTION System_Alarm
END INTERFACE

!----------------------------------------------------------------------------
!                                                               System_Calloc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Allocates zero-filled memory for an array of elements
!
! Allocates `nelem * elsize` bytes and sets every byte to zero.
! This calls the C function `calloc`.
!
! The function returns the address of the block as an integer. It
! returns 0 if the allocation fails.
!
! @note
! Release the block with [[System_Free]] when you no longer need it.
! @endnote
!
! Returns:
!   `System_Calloc` : `INTEGER(C_INTPTR_T)` - address of the block, or 0
!
! Examples
!
! - [test 1](|base|System/examples/System_Calloc_test_1.F90)
!
! See also: [[System_Malloc]], [[System_Realloc]], [[System_Free]]

INTERFACE
  FUNCTION System_Calloc(nelem, elsize) BIND(c, name="calloc")
    IMPORT :: C_SIZE_T, C_INTPTR_T
    INTEGER(C_SIZE_T), VALUE :: nelem, elsize
    !! `nelem` is the number of elements; `elsize` is the size of one
    !! element in bytes
    INTEGER(C_INTPTR_T) :: System_Calloc
    !! address of the block, or 0 on failure
  END FUNCTION System_Calloc
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    C_Clock
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Returns the processor time used by the program
!
! Returns the processor time used by the program so far, in clock
! ticks. This calls the C function `clock`.
!
! To get seconds, divide the difference of two calls by the C constant
! `CLOCKS_PER_SEC`. On POSIX systems it is 1000000.
!
! The function is not `PURE`: each call can return another value.
!
! @note
! This function was called `System_Clock`. It is now `C_Clock`, so it
! no longer hides the intrinsic subroutine `SYSTEM_CLOCK`.
! @endnote
!
! Returns:
!   `ans` : `INTEGER(C_LONG)` - processor time in clock ticks
!
! Examples
!
! - [test 1](|base|System/examples/C_Clock_test_1.F90)
! - [test 2](|base|System/examples/System_Clock_test_1.F90)
!
! See also: [[System_Time]], [[C_CPU_Time]]

INTERFACE
  FUNCTION C_Clock() RESULT(ans) BIND(c, name="clock")
    IMPORT :: C_LONG
    INTEGER(C_LONG) :: ans
    !! processor time in clock ticks
  END FUNCTION C_Clock
END INTERFACE

!----------------------------------------------------------------------------
!                                                              System_Memcpy
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Copies bytes from one memory block to another
!
! Copies `n` bytes from the address `src` to the address `dest`.
! This calls the C function `memcpy`.
!
! @warning
! The two blocks must not overlap. Both must hold at least `n` bytes.
! Otherwise the result is undefined.
! @endwarning
!
! Examples
!
! - [test 1](|base|System/examples/System_Memcpy_test_1.F90)
!
! See also: [[System_Malloc]]

INTERFACE
  SUBROUTINE System_Memcpy(dest, src, n) BIND(C, name='memcpy')
    IMPORT :: C_INTPTR_T, C_SIZE_T
    INTEGER(C_INTPTR_T), VALUE :: dest
    !! address of the destination block
    INTEGER(C_INTPTR_T), VALUE :: src
    !! address of the source block
    INTEGER(C_SIZE_T), VALUE :: n
    !! number of bytes to copy
  END SUBROUTINE System_Memcpy
END INTERFACE

!----------------------------------------------------------------------------
!                                                                System_Free
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Releases a block of memory
!
! Releases the block at the address `ptr`. This calls the C function
! `free`.
!
! The address must come from [[System_Malloc]], [[System_Calloc]] or
! [[System_Realloc]]. If `ptr` is 0, the call does nothing.
!
! @warning
! Do not use the block after this call. Do not release it twice.
! @endwarning
!
! Examples
!
! - [test 1](|base|System/examples/System_Free_test_1.F90)
!
! See also: [[System_Malloc]], [[System_Calloc]], [[System_Realloc]]

INTERFACE
  SUBROUTINE System_Free(ptr) BIND(c, name="free")
    IMPORT :: C_INTPTR_T
    INTEGER(C_INTPTR_T), VALUE :: ptr
    !! address of the block to release
  END SUBROUTINE System_Free
END INTERFACE

!----------------------------------------------------------------------------
!                                                              System_Malloc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Allocates a block of memory
!
! Allocates `size` bytes. This calls the C function `malloc`.
!
! The function returns the address of the block as an integer. It
! returns 0 if the allocation fails. The block is not initialized.
!
! @note
! Release the block with [[System_Free]] when you no longer need it.
! @endnote
!
! Returns:
!   `System_Malloc` : `INTEGER(C_INTPTR_T)` - address of the block, or 0
!
! Examples
!
! - [test 1](|base|System/examples/System_Malloc_test_1.F90)
!
! See also: [[System_Calloc]], [[System_Realloc]], [[System_Free]]

INTERFACE
  FUNCTION System_Malloc(size) BIND(c, name="malloc")
    IMPORT :: C_SIZE_T, C_INTPTR_T
    INTEGER(C_SIZE_T), VALUE :: size
    !! number of bytes to allocate
    INTEGER(C_INTPTR_T) :: System_Malloc
    !! address of the block, or 0 on failure
  END FUNCTION System_Malloc
END INTERFACE

!----------------------------------------------------------------------------
!                                                             System_Realloc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Changes the size of a block of memory
!
! Resizes the block at the address `ptr` to `size` bytes. This calls
! the C function `realloc`.
!
! The function keeps the old contents up to the smaller of the two
! sizes. The block may move, so use the returned address from now on.
! If `ptr` is 0, the call works like [[System_Malloc]].
!
! If the allocation fails, the function returns 0. The old block stays
! valid in that case.
!
! @warning
! After a successful call, the old address `ptr` is no longer valid.
! @endwarning
!
! Returns:
!   `System_Realloc` : `INTEGER(C_INTPTR_T)` - address of the block, or 0
!
! Examples
!
! - [test 1](|base|System/examples/System_Realloc_test_1.F90)
!
! See also: [[System_Malloc]], [[System_Calloc]], [[System_Free]]

INTERFACE
  FUNCTION System_Realloc(ptr, size) BIND(c, name="realloc")
    IMPORT :: C_SIZE_T, C_INTPTR_T
    INTEGER(C_INTPTR_T), VALUE :: ptr
    !! address of the block to resize
    INTEGER(C_SIZE_T), VALUE :: size
    !! new size in bytes
    INTEGER(C_INTPTR_T) :: System_Realloc
    !! address of the resized block, or 0 on failure
  END FUNCTION System_Realloc
END INTERFACE

!----------------------------------------------------------------------------
!                                                                System_Time
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Returns the current calendar time in seconds
!
! Returns the number of seconds since the Epoch, 1970-01-01 00:00:00
! UTC. This calls the C function `time`.
!
! If `tloc` is not null, the function also stores the result in the
! variable that `tloc` points to. Get such a pointer with `C_LOC`. Pass
! `C_NULL_PTR` to skip this.
!
! Returns:
!   `System_Time` : `INTEGER(C_LONG)` - seconds since the Epoch
!
! Examples
!
! - [test 1](|base|System/examples/System_Time_test_1.F90)
!
! See also: [[C_Clock]]

INTERFACE
  FUNCTION System_Time(tloc) BIND(c, name="time")
    IMPORT :: C_PTR, C_LONG
    TYPE(C_PTR), VALUE :: tloc
    !! pointer to a variable that receives the result, or `C_NULL_PTR`
    INTEGER(C_LONG) :: System_Time
    !! seconds since the Epoch
  END FUNCTION System_Time
END INTERFACE

!----------------------------------------------------------------------------
!                                                               System_Srand
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Sets the seed of the pseudo-random number generator
!
! Sets the seed of the sequence of integers returned by [[System_Rand]].
! This calls the C function `srand`.
!
! Calling `System_Srand` twice with the same `seed` repeats the same
! sequence. If you never call it, the generator starts with seed 1.
!
! Examples
!
! - [test 1](|base|System/examples/System_Srand_test_1.F90)
!
! See also: [[System_Rand]]

INTERFACE
  SUBROUTINE System_Srand(seed) BIND(c, name='srand')
    IMPORT C_INT
    INTEGER(kind=C_INT), VALUE, INTENT(IN) :: seed
    !! seed of the new sequence
  END SUBROUTINE System_Srand
END INTERFACE

!----------------------------------------------------------------------------
!                                                                System_Kill
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-04
! summary: Sends a signal to a process or a group of processes
!
! Sends the signal `signal` to the process or processes selected by
! `pid`. This calls the C function `kill`.
!
! The value of `pid` selects the receivers.
!
! - `pid > 0`: the process with that ID.
! - `pid = 0`: all processes in the process group of the caller.
! - `pid = -1`: all processes the caller may signal.
! - `pid < -1`: all processes in the group with ID `ABS(pid)`.
!
! If `signal` is 0, no signal is sent. The call only checks whether
! `pid` is valid and whether the caller may signal it.
!
! The call returns 0 on success and -1 on failure. A failure has one
! of these causes.
!
! - `EINVAL`: `signal` is invalid or not supported.
! - `EPERM`: the caller has no permission to signal any receiver.
! - `ESRCH`: no process or group matches `pid`.
!
! @note
! The caller needs permission to signal the receiver. Its real or
! effective user ID must match the real or saved ID of the receiver.
! A caller with special privileges can signal any process.
! @endnote
!
! Returns:
!   `c_ierr` : `INTEGER(C_INT)` - 0 on success, -1 on failure
!
! Examples
!
! - [test 1](|base|System/examples/System_Kill_test_1.F90)
!
! See also: [[System_Getpid]]

INTERFACE
  FUNCTION System_Kill(pid, signal) BIND(c, name="kill") RESULT(c_ierr)
    IMPORT C_INT
    INTEGER(kind=C_INT), VALUE, INTENT(in) :: pid
    !! ID of the process or group to signal, see the description
    INTEGER(kind=C_INT), VALUE, INTENT(in) :: signal
    !! signal number from `signal.h`; 0 only checks `pid`
    INTEGER(kind=C_INT) :: c_ierr
    !! 0 on success, -1 on failure
  END FUNCTION System_Kill
END INTERFACE

!----------------------------------------------------------------------------
!                                                               System_Errno
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-04
! summary: Returns the error code of the last failed C call
!
! Returns the C error code `errno` of the calling process.
! Many C routines set `errno` when they fail.
! Call `System_Errno` right after a failing routine to read the code.
! The value is only meaningful after a failure.
!
! Returns:
!   `System_Errno` : `INTEGER(C_INT)` - the current value of `errno`
!
! Examples
!
! - [test 1](|base|System/examples/System_Errno_test_1.F90)
!
! See also: [[System_Perror]], [[System_Unlink]]

INTERFACE
  INTEGER(kind=C_INT) FUNCTION System_Errno() BIND(C, name="my_errno")
    IMPORT C_INT
    !! the current value of `errno`
  END FUNCTION System_Errno
END INTERFACE

!----------------------------------------------------------------------------
!                                                             System_Geteuid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Returns the effective user ID of the current process
!
! Returns the effective user ID of the calling process.
! The call always succeeds. It has no error value.
!
! Returns:
!   `System_Geteuid` : `INTEGER(C_INT)` - effective user ID
!
! Examples
!
! - [test 1](|base|System/examples/System_Geteuid_test_1.F90)
!
! See also: [[System_Getuid]]

INTERFACE
  INTEGER(kind=C_INT) FUNCTION System_Geteuid() BIND(C, name="geteuid")
    IMPORT C_INT
    !! effective user ID
  END FUNCTION System_Geteuid
END INTERFACE

!----------------------------------------------------------------------------
!                                                               System_Getuid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Returns the real user ID of the current process
!
! Returns the real user ID of the calling process.
! The call always succeeds. It has no error value.
!
! Returns:
!   `System_Getuid` : `INTEGER(C_INT)` - real user ID
!
! Examples
!
! - [test 1](|base|System/examples/System_Getuid_test_1.F90)
!
! See also: [[System_Geteuid]]

INTERFACE
  INTEGER(kind=C_INT) FUNCTION System_Getuid() BIND(C, name="getuid")
    IMPORT C_INT
    !! real user ID
  END FUNCTION System_Getuid
END INTERFACE

!----------------------------------------------------------------------------
!                                                              System_Getegid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Returns the effective group ID of the current process
!
! Returns the effective group ID of the calling process.
! The call always succeeds. It has no error value.
!
! Returns:
!   `System_Getegid` : `INTEGER(C_INT)` - effective group ID
!
! Examples
!
! - [test 1](|base|System/examples/System_Getegid_test_1.F90)
!
! See also: [[System_Getgid]]

INTERFACE
  INTEGER(kind=C_INT) FUNCTION System_Getegid() BIND(C, name="getegid")
    IMPORT C_INT
    !! effective group ID
  END FUNCTION System_Getegid
END INTERFACE

!----------------------------------------------------------------------------
!                                                               System_Getgid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Returns the real group ID of the current process
!
! Returns the real group ID of the calling process.
! The call always succeeds. It has no error value.
!
! Returns:
!   `System_Getgid` : `INTEGER(C_INT)` - real group ID
!
! Examples
!
! - [test 1](|base|System/examples/System_Getgid_test_1.F90)
!
! See also: [[System_Getegid]]

INTERFACE
  INTEGER(kind=C_INT) FUNCTION System_Getgid() BIND(C, name="getgid")
    IMPORT C_INT
    !! real group ID
  END FUNCTION System_Getgid
END INTERFACE

!----------------------------------------------------------------------------
!                                                              System_Setsid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Creates a new session for the current process
!
! Creates a new session and makes the calling process its leader.
! The process also becomes the leader of a new process group.
! The new session has no controlling terminal.
!
! If the call succeeds, it returns the ID of the new process group.
! This equals the process ID of the caller.
! If it fails, it returns -1 and sets `errno`.
! Read the error code with [[System_Errno]].
!
! @note
! The call fails if the caller already leads a process group.
! @endnote
!
! Returns:
!   `System_Setsid` : `INTEGER(C_INT)` - new process group ID, or -1
!
! Examples
!
! - [test 1](|base|System/examples/System_Setsid_test_1.F90)
!
! See also: [[System_Getsid]], [[System_Errno]]

INTERFACE
  INTEGER(kind=C_INT) FUNCTION System_Setsid() BIND(C, name="setsid")
    IMPORT C_INT
    !! new process group ID, or -1 on failure
  END FUNCTION System_Setsid
END INTERFACE

!----------------------------------------------------------------------------
!                                                               System_Getsid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Returns the session ID of a process
!
! Returns the session ID of the process `c_pid`.
! If `c_pid` is 0, the call uses the calling process.
!
! If the call fails, it returns -1 and sets `errno`.
! Read the error code with [[System_Errno]].
!
! Returns:
!   `System_Getsid` : `INTEGER(C_INT)` - session ID, or -1 on failure
!
! Examples
!
! - [test 1](|base|System/examples/System_Getsid_test_1.F90)
!
! See also: [[System_Setsid]], [[System_Errno]]

INTERFACE
  INTEGER(kind=C_INT) FUNCTION System_Getsid(c_pid) BIND(C, name="getsid")
    IMPORT C_INT
    INTEGER(kind=C_INT), VALUE, INTENT(IN) :: c_pid
    !! process ID to query; 0 means the calling process
  END FUNCTION System_Getsid
END INTERFACE

!----------------------------------------------------------------------------
!                                                               System_Getpid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Returns the process ID of the current process
!
! Returns the process ID of the calling process.
! The call always succeeds. It has no error value.
!
! Returns:
!   `System_Getpid` : `INTEGER(C_INT)` - process ID
!
! Examples
!
! - [test 1](|base|System/examples/System_Getpid_test_1.F90)
!
! See also: [[System_Getppid]]

INTERFACE
  PURE INTEGER(kind=C_INT) FUNCTION System_Getpid() BIND(C, name="getpid")
    IMPORT C_INT
    !! process ID of the caller
  END FUNCTION System_Getpid
END INTERFACE

!----------------------------------------------------------------------------
!                                                              System_Getppid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Returns the parent process ID of the current process
!
! Returns the process ID of the parent of the calling process.
! The call always succeeds. It has no error value.
!
! Returns:
!   `System_Getppid` : `INTEGER(C_INT)` - parent process ID
!
! Examples
!
! - [test 1](|base|System/examples/System_Getppid_test_1.F90)
!
! See also: [[System_Getpid]]

INTERFACE
  INTEGER(kind=C_INT) FUNCTION System_Getppid() BIND(C, name="getppid")
    IMPORT C_INT
    !! parent process ID
  END FUNCTION System_Getppid
END INTERFACE

!----------------------------------------------------------------------------
!                                                                System_Umask
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Sets the file mode creation mask and returns the old one
!
! Sets the file mode creation mask of the process to `umask_value`.
! It returns the previous mask.
!
! Only the permission bits of `umask_value` are used.
! A bit set in the mask is cleared in the mode of each new file or
! directory.
!
! To read the mask, call `System_Umask` and then restore the returned
! value with a second call. The call always succeeds.
!
! Returns:
!   `System_Umask` : `INTEGER(C_INT)` - the previous mask
!
! Examples
!
! - [test 1](|base|System/examples/System_Umask_test_1.F90)

INTERFACE
  INTEGER(kind=C_INT) FUNCTION System_Umask(umask_value) BIND(C, name="umask")
    IMPORT C_INT
    INTEGER(kind=C_INT), VALUE :: umask_value
    !! new mask, for example `O'022'`
  END FUNCTION System_Umask
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 System_Rand
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Returns the next pseudo-random integer
!
! Returns the next integer of a pseudo-random sequence, from 0 to
! `RAND_MAX`. This calls the C function `rand`.
!
! Use [[System_Srand]] to set the seed of the sequence.
!
! Returns:
!   `System_Rand` : `INTEGER(C_INT)` - the next pseudo-random integer
!
! Examples
!
! - [test 1](|base|System/examples/System_Rand_test_1.F90)
!
! See also: [[System_Srand]]

INTERFACE
  INTEGER(kind=C_INT) FUNCTION System_Rand() BIND(C, name="rand")
    IMPORT C_INT
  END FUNCTION System_Rand
END INTERFACE

!----------------------------------------------------------------------------
!                                                             System_Initenv
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Resets the reader of the environment variable table
!
! Moves the reader of the environment table back to the first entry.
! Call it before you read the environment variables one by one.
!
! @warning
! Do not read the environment from several threads at once. Do not
! change the environment while you read it. The result is unreliable.
! @endwarning
!
! Examples
!
! - [test 1](|base|System/examples/System_Initenv_test_1.F90)

INTERFACE
  SUBROUTINE System_Initenv() BIND(C, NAME='my_initenv')
  END SUBROUTINE System_Initenv
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    C_Flush
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Flushes all C output streams
!
! Writes any buffered data of all open C output streams to their files.
! It also flushes `stdin` and `stdout`.
!
! Examples
!
! - [test 1](|base|System/examples/C_Flush_test_1.F90)

INTERFACE
  SUBROUTINE C_Flush() BIND(C, name="my_flush")
  END SUBROUTINE C_Flush
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   C_Signal
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Installs a handler for a signal
!
! Sets `sighandler` as the function that runs when the process receives
! `signal`. This calls the C function `signal`.
!
! The result is the handler that was active before. Keep it to restore
! the old behaviour later.
!
! Get `sighandler` with `C_FUNLOC`. The handler must be a `BIND(C)`
! subroutine with one `INTEGER(C_INT), VALUE` argument.
!
! Returns:
!   `C_Signal` : `TYPE(C_FUNPTR)` - the previous handler
!
! Examples
!
! - [test 1](|base|System/examples/C_Signal_test_1.F90)

INTERFACE
  FUNCTION C_Signal(signal, sighandler) BIND(c, name='signal')
    IMPORT :: C_INT, C_FUNPTR
    INTEGER(C_INT), VALUE, INTENT(in) :: signal
    !! signal number, for example `SIGTERM`
    TYPE(C_FUNPTR), VALUE, INTENT(in) :: sighandler
    !! the new handler
    TYPE(C_FUNPTR) :: C_Signal
    !! the previous handler
  END FUNCTION C_Signal
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    C_Access
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Checks whether a file exists or can be accessed
!
! Checks the file `c_pathname` against the access mode `c_amode`.
! This calls the C function `access`.
!
! `c_amode` holds the C constants `F_OK`, `R_OK`, `W_OK`, `X_OK`, or
! a sum of them. `F_OK` tests only that the file exists.
!
! @note
! `c_pathname` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `c_ierr` : `INTEGER(C_INT)` - 0 if access works, -1 otherwise
!
! Examples
!
! - [test 1](|base|System/examples/C_Access_test_1.F90)
!
! See also: [[System_Access]]

INTERFACE
  FUNCTION C_Access(c_pathname, c_amode) BIND(C, name="my_access") &
    RESULT(c_ierr)
    IMPORT :: C_CHAR, C_INT
    CHARACTER(kind=C_CHAR, len=1), INTENT(in) :: c_pathname(*)
    !! path of the file, ended by `C_NULL_CHAR`
    INTEGER(kind=C_INT), VALUE :: c_amode
    !! access mode to test, a sum of `F_OK`, `R_OK`, `W_OK`, `X_OK`
    INTEGER(kind=C_INT) :: c_ierr
    !! 0 if access works, -1 otherwise
  END FUNCTION C_Access
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    C_Utime
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Sets the access and modification times of a file
!
! Sets the access time and the modification time of the file
! `c_pathname`. This calls the C function `utime`.
!
! Both times are in seconds since the Epoch.
!
! @note
! `c_pathname` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `c_ierr` : `INTEGER(C_INT)` - 0 on success, -1 on failure
!
! Examples
!
! - [test 1](|base|System/examples/C_Utime_test_1.F90)
!
! See also: [[System_Utime]]

INTERFACE
 FUNCTION C_Utime(c_pathname, c_times) BIND(C, name="my_utime") RESULT(c_ierr)
    IMPORT C_CHAR, C_INT
    CHARACTER(kind=C_CHAR, len=1), INTENT(in) :: c_pathname(*)
    !! path of the file, ended by `C_NULL_CHAR`
    INTEGER(kind=C_INT), INTENT(in) :: c_times(2)
    !! `c_times(1)` is the access time, `c_times(2)` the modification time
    INTEGER(kind=C_INT) :: c_ierr
    !! 0 on success, -1 on failure
  END FUNCTION C_Utime
END INTERFACE

!----------------------------------------------------------------------------
!                                                            System_RealPath
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Resolves a path to an absolute path without symbolic links
!
! Returns a C pointer to the canonical absolute path of `c_input`.
! This calls the C function `realpath`.
!
! The memory behind the pointer comes from `malloc`. Convert it to a
! Fortran string, then release it with `System_Free`. If `realpath`
! fails, the result is `C_NULL_PTR`.
!
! @note
! `c_input` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `c_buffer` : `TYPE(C_PTR)` - the resolved path, or `C_NULL_PTR`
!
! Examples
!
! - [test 1](|base|System/examples/C_RealPath_test_1.F90)
!
! See also: [[System_RealPath]], [[System_Free]]

INTERFACE
  FUNCTION C_RealPath(c_input) BIND(c, name="my_realpath") RESULT(c_buffer)
    IMPORT C_CHAR, C_SIZE_T, C_PTR, C_INT
    CHARACTER(kind=C_CHAR), INTENT(in) :: c_input(*)
    !! path to resolve, ended by `C_NULL_CHAR`
    TYPE(C_PTR) :: c_buffer
    !! resolved path, or `C_NULL_PTR` on failure
  END FUNCTION C_RealPath
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   C_Issock
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Tests whether a path is a socket
!
! Returns 1 if `pathname` exists and is a socket. Returns 0 in all other
! cases, including when the path does not exist.
!
! @note
! `pathname` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `c_ierr` : `INTEGER(C_INT)` - 1 for a socket, 0 otherwise
!
! Examples
!
! - [test 1](|base|System/examples/C_Issock_test_1.F90)
!
! See also: [[System_Issock]]

INTERFACE
  FUNCTION C_Issock(pathname) BIND(C, name="my_issock") RESULT(c_ierr)
    IMPORT :: C_CHAR, C_INT
    CHARACTER(kind=C_CHAR, len=1), INTENT(in) :: pathname(*)
    !! path to test, ended by `C_NULL_CHAR`
    INTEGER(kind=C_INT) :: c_ierr
    !! 1 for a socket, 0 otherwise
  END FUNCTION C_Issock
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     C_Time
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Returns the current calendar time in seconds
!
! Returns the number of seconds since the Epoch, 1970-01-01 00:00:00
! UTC. This calls the C function `time`.
!
! @note
! The C function expects a pointer in `tloc`, but this interface passes
! an integer. Always pass `0_C_LONG`, which is the null pointer.
! @endnote
!
! @note
! [[System_Time]] binds the same C function with the right argument
! type. Use `System_Time(C_NULL_PTR)` in new code. `C_Time` stays only
! for existing callers and may be removed later.
! @endnote
!
! Returns:
!   `C_Time` : `INTEGER(C_LONG)` - seconds since the Epoch
!
! Examples
!
! - [test 1](|base|System/examples/C_Time_test_1.F90)
!
! See also: [[System_Time]]

INTERFACE
  FUNCTION C_Time(tloc) BIND(c, name='time')
    IMPORT :: C_LONG
    INTEGER(kind=C_LONG), INTENT(in), VALUE :: tloc
    !! must be `0_C_LONG`; the result is not stored
    INTEGER(kind=C_LONG) :: C_Time
    !! seconds since the Epoch
  END FUNCTION C_Time
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     C_Chown
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Changes the owner and the group of a file
!
! Changes the owner and the group of the file `c_dirname`.
! This calls the C function `chown` through a small wrapper.
!
! Pass -1 for `c_owner` or `c_group` to leave that value unchanged.
!
! @note
! `c_dirname` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `c_ierr` : `INTEGER(C_INT)` - 0 on success, -1 on failure
!
! Examples
!
! - [test 1](|base|System/examples/C_Chown_test_1.F90)
!
! See also: [[System_Chown]]

INTERFACE
  FUNCTION C_Chown(c_dirname, c_owner, c_group) &
    BIND(C, name="my_chown") RESULT(c_ierr)
    IMPORT :: C_CHAR, C_INT
    CHARACTER(kind=C_CHAR, len=1), INTENT(IN) :: c_dirname(*)
    !! path of the file, ended by `C_NULL_CHAR`
    INTEGER(kind=C_INT), INTENT(IN), VALUE :: c_owner
    !! user ID of the new owner, or -1 to keep the owner
    INTEGER(kind=C_INT), INTENT(IN), VALUE :: c_group
    !! group ID of the new group, or -1 to keep the group
    INTEGER(kind=C_INT) :: c_ierr
    !! 0 on success, -1 on failure
  END FUNCTION C_Chown
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     C_Link
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Creates a hard link to a file
!
! Creates the new name `c_newname` for the existing file `c_oldname`.
! Both names then refer to the same file.
! This calls the C function `link`.
!
! @note
! `c_oldname` and `c_newname` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `c_ierr` : `INTEGER(C_INT)` - 0 on success, -1 on failure
!
! Examples
!
! - [test 1](|base|System/examples/C_Link_test_1.F90)
!
! See also: [[System_Link]], [[C_Unlink]]

INTERFACE
  FUNCTION C_Link(C_Oldname, C_Newname) &
    BIND(C, name="link") RESULT(c_ierr)
    IMPORT C_CHAR, C_INT
    CHARACTER(kind=C_CHAR, len=1), INTENT(in) :: c_oldname(*)
    !! path of the existing file, ended by `C_NULL_CHAR`
    CHARACTER(kind=C_CHAR, len=1), INTENT(in) :: c_newname(*)
    !! path of the new link, ended by `C_NULL_CHAR`
    INTEGER(kind=C_INT) :: c_ierr
    !! 0 on success, -1 on failure
  END FUNCTION C_Link
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    C_Unlink
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Removes a file name
!
! Removes the name `c_fname` from the file system.
! The file itself is deleted when no other name refers to it.
! This calls the C function `unlink`.
!
! @note
! `c_fname` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `c_ierr` : `INTEGER(C_INT)` - 0 on success, -1 on failure
!
! Examples
!
! - [test 1](|base|System/examples/C_Unlink_test_1.F90)
!
! See also: [[System_Unlink]], [[C_Link]], [[C_Remove]]

INTERFACE
  FUNCTION C_Unlink(C_Fname) &
    BIND(C, name="unlink") RESULT(c_ierr)
    IMPORT C_CHAR, C_INT
    CHARACTER(kind=C_CHAR, len=1) :: c_fname(*)
    !! path of the file name to remove, ended by `C_NULL_CHAR`
    INTEGER(kind=C_INT) :: c_ierr
    !! 0 on success, -1 on failure
  END FUNCTION C_Unlink
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    C_Chdir
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Changes the current working directory
!
! Makes the directory `c_path` the current working directory of the
! program. This calls the C function `chdir`.
!
! @note
! `c_path` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `C_Chdir` : `INTEGER(C_INT)` - 0 on success, -1 on failure
!
! Examples
!
! - [test 1](|base|System/examples/C_Chdir_test_1.F90)
!
! See also: [[System_Chdir]]

INTERFACE
  INTEGER(kind=C_INT) FUNCTION C_Chdir(C_Path) &
    BIND(C, name="chdir")
    IMPORT C_CHAR, C_INT
    CHARACTER(kind=C_CHAR) :: c_path(*)
    !! path of the new directory, ended by `C_NULL_CHAR`
  END FUNCTION C_Chdir
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   C_Remove
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Removes a file or an empty directory
!
! Deletes the file or the empty directory `c_path`.
! This calls the C function `remove`.
!
! @note
! `c_path` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `c_err` : `INTEGER(C_INT)` - 0 on success, nonzero on failure
!
! Examples
!
! - [test 1](|base|System/examples/C_Remove_test_1.F90)
!
! See also: [[System_Remove]], [[C_Unlink]]

INTERFACE
  FUNCTION C_Remove(C_Path) BIND(c, name="remove") RESULT(c_err)
    IMPORT C_CHAR, C_INT
    CHARACTER(kind=C_CHAR, len=1), INTENT(in) :: C_Path(*)
    !! path to remove, ended by `C_NULL_CHAR`
    INTEGER(C_INT) :: c_err
    !! 0 on success, nonzero on failure
  END FUNCTION C_Remove
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   C_Rename
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Renames or moves a file
!
! Renames the file `c_input` to `c_output`.
! This calls the C function `rename`.
!
! @note
! `c_input` and `c_output` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `c_err` : `INTEGER(C_INT)` - 0 on success, nonzero on failure
!
! Examples
!
! - [test 1](|base|System/examples/C_Rename_test_1.F90)
!
! See also: [[System_Rename]]

INTERFACE
  FUNCTION C_Rename(C_Input, C_Output) BIND(c, name="rename") RESULT(C_Err)
    IMPORT C_CHAR, C_INT
    CHARACTER(kind=C_CHAR), INTENT(in) :: C_Input(*)
    !! current path, ended by `C_NULL_CHAR`
    CHARACTER(kind=C_CHAR), INTENT(in) :: C_Output(*)
    !! new path, ended by `C_NULL_CHAR`
    INTEGER(C_INT) :: C_Err
    !! 0 on success, nonzero on failure
  END FUNCTION C_Rename
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    C_Chmod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Changes the permission bits of a file
!
! Sets the permission bits of the file `filename` to `mode`.
! This calls the C function `chmod`.
!
! @note
! `filename` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `ierr` : `INTEGER(C_INT)` - 0 on success, -1 on failure
!
! Examples
!
! - [test 1](|base|System/examples/C_Chmod_test_1.F90)
!
! See also: [[System_Chmod]]

INTERFACE
  FUNCTION C_Chmod(filename, mode) BIND(c, name="chmod") RESULT(ierr)
    IMPORT C_CHAR, C_INT
    CHARACTER(kind=C_CHAR), INTENT(IN) :: filename(*)
    !! path of the file, ended by `C_NULL_CHAR`
    INTEGER(C_INT), VALUE, INTENT(IN) :: mode
    !! new permission bits, for example `INT(O"644", C_INT)`
    INTEGER(C_INT) :: ierr
    !! 0 on success, -1 on failure
  END FUNCTION C_Chmod
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   C_Setenv
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Sets an environment variable
!
! Sets the environment variable `c_name` to the text `c_value`.
! This calls the C function `setenv`.
!
! If the variable exists and `c_overwrite` is not 0, its value is
! replaced. If `c_overwrite` is 0, the old value is kept, and the call
! still returns 0.
!
! @note
! `c_name` and `c_value` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `C_Setenv` : `INTEGER(C_INT)` - 0 on success, -1 on failure
!
! Examples
!
! - [test 1](|base|System/examples/C_Setenv_test_1.F90)
! - [test 2](|base|System/examples/C_Setenv_test_2.F90)
!
! See also: [[Set_Environment_Variable]], [[C_Unsetenv]]

INTERFACE
  INTEGER(kind=C_INT) FUNCTION C_Setenv(C_Name, C_VALUE, c_overwrite) &
    BIND(C, NAME="setenv")
    IMPORT C_INT, C_CHAR
    CHARACTER(kind=C_CHAR) :: C_Name(*)
    !! name of the variable, ended by `C_NULL_CHAR`
    CHARACTER(kind=C_CHAR) :: C_VALUE(*)
    !! new value, ended by `C_NULL_CHAR`
    INTEGER(kind=C_INT), VALUE, INTENT(IN) :: c_overwrite
    !! non-zero to replace an existing value, 0 to keep it
  END FUNCTION C_Setenv
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 C_Unsetenv
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Removes an environment variable
!
! Removes the variable `c_name` from the environment.
! This calls the C function `unsetenv`.
!
! @note
! `c_name` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `C_Unsetenv` : `INTEGER(C_INT)` - 0 on success, -1 on failure
!
! Examples
!
! - [test 1](|base|System/examples/C_Unsetenv_test_1.F90)
!
! See also: [[System_Unsetenv]], [[C_Setenv]]

INTERFACE
  INTEGER(kind=C_INT) FUNCTION C_Unsetenv(C_Name) &
    BIND(C, NAME="unsetenv")
    IMPORT C_INT, C_CHAR
    CHARACTER(len=1, kind=C_CHAR) :: C_Name(*)
    !! name of the variable, ended by `C_NULL_CHAR`
  END FUNCTION C_Unsetenv
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  C_Readenv
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Reads the next entry of the environment table
!
! Copies the next entry of the environment table into `c_string`.
! An entry has the form `NAME=VALUE`.
!
! Call [[System_Initenv]] first. Then call `C_Readenv` again for each
! entry. After the last entry, the call returns an empty string and moves
! the reader back to the first entry. If `System_Initenv` was never
! called, the first call calls it and returns the first entry.
!
! @warning
! Fill `c_string` with non-null characters before the call, and end it
! with `C_NULL_CHAR`. The routine copies at most as many characters as
! `c_string` holds before the first `C_NULL_CHAR`. A longer entry is cut.
! @endwarning
!
! Examples
!
! - [test 1](|base|System/examples/C_Readenv_test_1.F90)
!
! See also: [[System_Readenv]], [[System_Initenv]]

INTERFACE
  SUBROUTINE C_Readenv(C_String) &
    BIND(C, NAME='my_readenv')
    IMPORT C_CHAR, C_INT, C_PTR, C_SIZE_T
    CHARACTER(kind=C_CHAR), INTENT(OUT) :: c_string(*)
    !! buffer that receives the entry, ended by `C_NULL_CHAR`
  END SUBROUTINE C_Readenv
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   C_Putenv
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Adds or changes an environment variable
!
! Sets a variable from the text `c_string`, which has the form
! `NAME=VALUE`. This calls the C function `putenv`.
!
! @warning
! The environment keeps a pointer to `c_string`, not a copy. Keep the
! memory valid while the variable is in use.
! @endwarning
!
! @note
! `c_string` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `C_Putenv` : `INTEGER(C_INT)` - 0 on success, nonzero on failure
!
! Examples
!
! - [test 1](|base|System/examples/C_Putenv_test_1.F90)
!
! See also: [[System_Putenv]], [[C_Setenv]]

INTERFACE
  INTEGER(kind=C_INT) FUNCTION C_Putenv(C_String) &
    BIND(C, name="putenv")
    IMPORT C_INT, C_CHAR
    CHARACTER(kind=C_CHAR) :: C_String(*)
    !! the text `NAME=VALUE`, ended by `C_NULL_CHAR`
  END FUNCTION C_Putenv
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   C_Isfifo
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Tests whether a path is a named pipe (FIFO)
!
! Tests whether `pathname` is a named pipe. This calls the C function
! `stat`.
!
! The function follows symbolic links. A missing path gives 0.
!
! @note
! `pathname` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `c_ierr` : `INTEGER(C_INT)` - 1 if the path is a named pipe, 0 if not
!
! Examples
!
! - [test 1](|base|System/examples/C_Isfifo_test_1.F90)
!
! See also: [[C_Isreg]], [[C_Isdir]], [[C_Ischr]], [[C_Isblk]],
! [[C_Islnk]]

INTERFACE
  FUNCTION C_Isfifo(pathname) &
    BIND(C, name="my_isfifo") RESULT(c_ierr)
    IMPORT C_CHAR, C_INT
    CHARACTER(kind=C_CHAR, len=1), INTENT(in) :: pathname(*)
    !! path to test, ended by `C_NULL_CHAR`
    INTEGER(kind=C_INT) :: c_ierr
    !! 1 if the path is a named pipe, 0 if not
  END FUNCTION C_Isfifo
END INTERFACE

!----------------------------------------------------------------------------
!                                                        C_Ischr
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Tests whether a path is a character device
!
! Tests whether `pathname` is a character device. This calls the C
! function `stat`.
!
! The function follows symbolic links. A missing path gives 0.
!
! @note
! `pathname` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `c_ierr` : `INTEGER(C_INT)` - 1 if a character device, 0 if not
!
! Examples
!
! - [test 1](|base|System/examples/C_Ischr_test_1.F90)
!
! See also: [[C_Isreg]], [[C_Isdir]], [[C_Isfifo]], [[C_Isblk]],
! [[C_Islnk]]

INTERFACE
  FUNCTION C_Ischr(pathname) &
    BIND(C, name="my_ischr") RESULT(c_ierr)
    IMPORT C_CHAR, C_INT
    CHARACTER(kind=C_CHAR, len=1), INTENT(in) :: pathname(*)
    !! path to test, ended by `C_NULL_CHAR`
    INTEGER(kind=C_INT) :: c_ierr
    !! 1 if the path is a character device, 0 if not
  END FUNCTION C_Ischr
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    C_Isreg
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Tests whether a path is a regular file
!
! Tests whether `pathname` is a regular file. This calls the C
! function `stat`.
!
! The function follows symbolic links. A missing path gives 0.
!
! @note
! `pathname` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `c_ierr` : `INTEGER(C_INT)` - 1 if a regular file, 0 if not
!
! Examples
!
! - [test 1](|base|System/examples/C_Isreg_test_1.F90)
!
! See also: [[C_Isdir]], [[C_Isfifo]], [[C_Ischr]], [[C_Isblk]],
! [[C_Islnk]]

INTERFACE
  FUNCTION C_Isreg(pathname) &
    BIND(C, name="my_isreg") RESULT(c_ierr)
    IMPORT :: C_CHAR, C_INT
    CHARACTER(kind=C_CHAR, len=1), INTENT(in) :: pathname(*)
    !! path to test, ended by `C_NULL_CHAR`
    INTEGER(kind=C_INT) :: c_ierr
    !! 1 if the path is a regular file, 0 if not
  END FUNCTION C_Isreg
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    C_Islnk
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Tests whether a path is a symbolic link
!
! Tests whether `pathname` is a symbolic link. This calls the C
! function `lstat`.
!
! The function does not follow links, so it tests the link itself.
! A missing path gives 0.
!
! @note
! `pathname` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `c_ierr` : `INTEGER(C_INT)` - 1 if a symbolic link, 0 if not
!
! Examples
!
! - [test 1](|base|System/examples/C_Islnk_test_1.F90)
!
! See also: [[C_Isreg]], [[C_Isdir]], [[C_Isfifo]], [[C_Ischr]],
! [[C_Isblk]]

INTERFACE
  FUNCTION C_Islnk(pathname) &
    BIND(C, name="my_islnk") RESULT(c_ierr)
    IMPORT C_CHAR, C_INT
    CHARACTER(kind=C_CHAR, len=1), INTENT(IN) :: pathname(*)
    !! path to test, ended by `C_NULL_CHAR`
    INTEGER(kind=C_INT) :: c_ierr
    !! 1 if the path is a symbolic link, 0 if not
  END FUNCTION C_Islnk
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    C_Isblk
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Tests whether a path is a block device
!
! Tests whether `pathname` is a block device. This calls the C
! function `stat`.
!
! The function follows symbolic links. A missing path gives 0.
!
! @note
! `pathname` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `c_ierr` : `INTEGER(C_INT)` - 1 if a block device, 0 if not
!
! Examples
!
! - [test 1](|base|System/examples/C_Isblk_test_1.F90)
!
! See also: [[C_Isreg]], [[C_Isdir]], [[C_Isfifo]], [[C_Ischr]],
! [[C_Islnk]]

INTERFACE
  FUNCTION C_Isblk(pathname) &
    BIND(C, name="my_isblk") RESULT(c_ierr)
    IMPORT :: C_CHAR, C_INT
    CHARACTER(kind=C_CHAR, len=1), INTENT(IN) :: pathname(*)
    !! path to test, ended by `C_NULL_CHAR`
    INTEGER(kind=C_INT) :: c_ierr
    !! 1 if the path is a block device, 0 if not
  END FUNCTION C_Isblk
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    C_Isdir
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Tests whether a path is a directory
!
! Tests whether `dirname` is a directory. This calls the C function
! `stat`.
!
! The function follows symbolic links. A missing path gives 0.
!
! @note
! `dirname` must end with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `c_ierr` : `INTEGER(C_INT)` - 1 if a directory, 0 if not
!
! Examples
!
! - [test 1](|base|System/examples/C_Isdir_test_1.F90)
!
! See also: [[C_Isreg]], [[C_Isfifo]], [[C_Ischr]], [[C_Isblk]],
! [[C_Islnk]]

INTERFACE
  FUNCTION C_Isdir(dirname) &
    BIND(C, name="my_isdir") RESULT(c_ierr)
    IMPORT :: C_CHAR, C_INT
    CHARACTER(kind=C_CHAR, len=1), INTENT(IN) :: dirname(*)
    !! path to test, ended by `C_NULL_CHAR`
    INTEGER(kind=C_INT) :: c_ierr
    !! 1 if the path is a directory, 0 if not
  END FUNCTION C_Isdir
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 C_CPU_Time
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Gets the CPU time used by the program
!
! Gets the CPU time used by the program so far, in seconds.
! This calls the C function `times`.
!
! The call sets three values. `user` is the time spent in the program
! code. `system` is the time spent in the kernel for the program.
! `total` is their sum.
!
! The values are single precision.
!
! Examples
!
! - [test 1](|base|System/examples/C_CPU_Time_test_1.F90)
!
! See also: [[C_Clock]]

INTERFACE
  SUBROUTINE C_CPU_Time(total, user, system) &
    BIND(C, NAME='my_cpu_time')
    IMPORT :: C_FLOAT
    REAL(C_FLOAT) :: total, user, system
    !! `total` is `user + system`, in seconds.
    !! `user` is the user CPU time and `system` is the system CPU time
  END SUBROUTINE C_CPU_Time
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   C_Perror
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Prints a message for the last system error
!
! Prints `prefix`, a colon and the text of the last system error to
! the standard error unit. This calls the C function `perror`.
!
! The text comes from the C variable `errno`. A failed system call
! sets it.
!
! @note
! `prefix` must end with `C_NULL_CHAR`.
! @endnote
!
! Examples
!
! - [test 1](|base|System/examples/C_Perror_test_1.F90)
!
! See also: [[System_Errno]]

INTERFACE
  SUBROUTINE C_Perror(prefix) BIND(C, name="perror")
    IMPORT C_CHAR
    CHARACTER(kind=C_CHAR) :: prefix(*)
    !! text printed before the error text, ended by `C_NULL_CHAR`
  END SUBROUTINE C_Perror
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    C_Uname
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Gets one item of the system name data
!
! Copies one item of the system name data into `BUF`. The letter
! `WHICH` selects the item.
!
! 1. `"s"` gives the operating system name.
! 2. `"n"` gives the node name of the machine.
! 3. `"r"` gives the release of the operating system.
! 4. `"v"` gives the version of the operating system.
! 5. `"m"` gives the hardware name.
! 6. `"T"` prints all five items to the standard error unit. It sets
!    `BUF` to blanks.
!
! Any other letter prints an error message and sets `BUF` to
! `"UNKNOWN"`. A failed system call also gives `"UNKNOWN"`.
!
! The text has at most `BUFLEN` characters. The routine fills the rest
! of `BUF`, up to `BUFLEN`, with blanks.
!
! @note
! `BUF` must hold at least `BUFLEN` characters.
! @endnote
!
! Examples
!
! - [test 1](|base|System/examples/C_Uname_test_1.F90)
!
! See also: [[C_Gethostname]]

INTERFACE
  SUBROUTINE C_Uname(WHICH, BUF, BUFLEN) BIND(C, NAME='my_uname')
    IMPORT :: C_CHAR, C_INT
    IMPLICIT NONE
    CHARACTER(KIND=C_CHAR), INTENT(in) :: WHICH
    !! letter that selects the item: `s`, `n`, `r`, `v`, `m` or `T`
    CHARACTER(KIND=C_CHAR), INTENT(out) :: BUF(*)
    !! receives the text, padded with blanks
    INTEGER(C_INT), INTENT(in) :: BUFLEN
    !! number of characters of `BUF` to fill
  END SUBROUTINE C_Uname
END INTERFACE

!----------------------------------------------------------------------------
!                                                              C_Gethostname
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Gets the host name of the machine
!
! Copies the host name of the machine into `c_buf`. This calls the C
! function `gethostname`.
!
! If the name is longer than `c_buflen`, the system cuts it. The
! result may then lack the end character.
!
! The C type of `c_buflen` is `size_t`, so pass an
! `INTEGER(C_SIZE_T)` value, for example `256_C_SIZE_T`.
!
! @note
! The function does not fill the rest of `c_buf` with blanks. The
! text ends with `C_NULL_CHAR`.
! @endnote
!
! Returns:
!   `C_Gethostname` : `INTEGER(C_INT)` - 0 on success, -1 on failure
!
! Examples
!
! - [test 1](|base|System/examples/C_Gethostname_test_1.F90)
!
! See also: [[C_Uname]]

INTERFACE
  FUNCTION C_Gethostname(c_buf, c_buflen) BIND(C, NAME='gethostname')
    IMPORT :: C_CHAR, C_INT, C_SIZE_T
    INTEGER(kind=C_INT) :: C_Gethostname
    !! 0 on success, -1 on failure
    CHARACTER(KIND=C_CHAR), INTENT(out) :: c_buf(*)
    !! receives the host name, ended by `C_NULL_CHAR`
    INTEGER(C_SIZE_T), INTENT(in), VALUE :: c_buflen
    !! size of `c_buf` in characters
  END FUNCTION C_Gethostname
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  C_Getlogin
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Returns the login name of the current user
!
! Returns a C pointer to the login name of the user. This calls the C
! function `getlogin`.
!
! The result is a null pointer if the system cannot find the name.
! Use `C_F_POINTER` to read the characters behind the pointer.
!
! @note
! The text belongs to the C library. Do not free it. A later call can
! overwrite it.
! @endnote
!
! Returns:
!   `c_username` : `TYPE(C_PTR)` - pointer to the name, ended by
!   `C_NULL_CHAR`
!
! Examples
!
! - [test 1](|base|System/examples/C_Getlogin_test_1.F90)
!
! See also: [[C_Getpwuid]]

INTERFACE
  FUNCTION C_Getlogin() &
    BIND(c, name="getlogin") RESULT(c_username)
    IMPORT C_INT, C_PTR
    TYPE(C_PTR) :: c_username
    !! pointer to the login name, null if not found
  END FUNCTION C_Getlogin
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     C_Perm
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Converts a file mode into a text such as `drwxr-xr-x`
!
! Returns a C pointer to a text that describes the file mode `c_mode`.
! Use the `st_mode` value of [[C_Stat]] as input.
!
! The text has 14 characters, in the style of `ls -l`:
!
! 1. The file type: `-` regular file, `d` directory, `l` symbolic
!    link, `b` block device, `c` character device, `p` named pipe,
!    `s` socket, `?` unknown.
! 2. Nine permission characters for owner, group and others. Each
!    group shows `r`, `w` and `x`, or `-` if the right is missing.
! 3. A blank.
! 4. Three flags: `U` for set-user-ID, `G` for set-group-ID and `S` for
!    the sticky bit. A missing flag shows `-`.
!
! @note
! The text sits in a static C buffer. The next call overwrites it.
! Copy it before you call `C_Perm` again.
! @endnote
!
! Returns:
!   `c_permissions` : `TYPE(C_PTR)` - pointer to the text, ended by
!   `C_NULL_CHAR`
!
! Examples
!
! - [test 1](|base|System/examples/C_Perm_test_1.F90)
!
! See also: [[C_Stat]]

INTERFACE
  FUNCTION C_Perm(c_mode) &
    BIND(c, name="my_get_perm") RESULT(c_permissions)
    IMPORT C_INT, C_PTR, C_LONG
    INTEGER(kind=C_LONG), VALUE :: c_mode
    !! file mode, for example the `st_mode` value of [[C_Stat]]
    TYPE(C_PTR) :: c_permissions
    !! pointer to the permission text
  END FUNCTION C_Perm
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 C_Getgrgid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Gets the name of a group from its group ID
!
! Copies the name of the group with ID `c_gid` into `c_groupname`. This
! calls the C function `getgrgid`.
!
! If the group does not exist, `c_groupname` becomes an empty text and
! the result is 1. The function prints nothing.
!
! `c_buflen` is the size of `c_groupname`. The function copies at most
! `c_buflen - 1` characters and always adds `C_NULL_CHAR`. A longer
! name is cut.
!
! The result does not depend on `errno`. A successful lookup may still
! set `errno`.
!
! Returns:
!   `c_ierr` : `INTEGER(C_INT)` - 0 if the group exists, otherwise 1
!
! Examples
!
! - [test 1](|base|System/examples/C_Getgrgid_test_1.F90)
! - [test 2](|base|System/examples/C_Getgrgid_test_2.F90)
!
! See also: [[C_Getpwuid]], [[C_Stat]]

INTERFACE
  FUNCTION C_Getgrgid(C_Gid, C_Groupname, c_buflen) &
    BIND(c, name="my_getgrgid") RESULT(c_ierr)
    IMPORT C_INT, C_CHAR, C_LONG_LONG, C_SIZE_T
    INTEGER(kind=C_LONG_LONG), VALUE, INTENT(in) :: c_gid
    !! group ID
    CHARACTER(kind=C_CHAR), INTENT(out) :: c_groupname(*)
    !! receives the group name, ended by `C_NULL_CHAR`
    INTEGER(kind=C_SIZE_T), VALUE, INTENT(in) :: c_buflen
    !! size of `c_groupname`, including the null character
    INTEGER(kind=C_INT) :: c_ierr
    !! 0 if the group exists, otherwise 1
  END FUNCTION C_Getgrgid
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 C_Getpwuid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Gets the name of a user from its user ID
!
! Copies the name of the user with ID `c_uid` into `c_username`. This
! calls the C function `getpwuid`.
!
! If the user does not exist, `c_username` becomes an empty text and
! the result is 1. The function prints nothing.
!
! `c_buflen` is the size of `c_username`. The function copies at most
! `c_buflen - 1` characters and always adds `C_NULL_CHAR`. A longer
! name is cut.
!
! The result does not depend on `errno`. A successful lookup may still
! set `errno`.
!
! Returns:
!   `c_ierr` : `INTEGER(C_INT)` - 0 if the user exists, otherwise 1
!
! Examples
!
! - [test 1](|base|System/examples/C_Getpwuid_test_1.F90)
! - [test 2](|base|System/examples/C_Getpwuid_test_2.F90)
!
! See also: [[C_Getgrgid]], [[C_Getlogin]], [[C_Stat]]

INTERFACE
  FUNCTION C_Getpwuid(C_Uid, C_Username, c_buflen) &
    BIND(c, name="my_getpwuid") RESULT(c_ierr)
    IMPORT C_INT, C_CHAR, C_LONG_LONG, C_SIZE_T
    INTEGER(kind=C_LONG_LONG), VALUE, INTENT(in) :: c_uid
    !! user ID
    CHARACTER(kind=C_CHAR), INTENT(out) :: c_username(*)
    !! receives the user name, ended by `C_NULL_CHAR`
    INTEGER(kind=C_SIZE_T), VALUE, INTENT(in) :: c_buflen
    !! size of `c_username`, including the null character
    INTEGER(kind=C_INT) :: c_ierr
    !! 0 if the user exists, otherwise 1
  END FUNCTION C_Getpwuid
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     C_Stat
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Gets information about a file
!
! Fills `cvalues` with the status of the file `buffer`. This calls the
! C function `stat`, which follows symbolic links.
!
! The array `cvalues` has 13 entries. Entry `k` holds this value:
!
! 1. `cvalues(1)`: ID of the device that holds the file.
! 2. `cvalues(2)`: inode number.
! 3. `cvalues(3)`: file mode. Pass it to [[C_Perm]].
! 4. `cvalues(4)`: number of hard links.
! 5. `cvalues(5)`: user ID of the owner.
! 6. `cvalues(6)`: group ID of the owner.
! 7. `cvalues(7)`: device ID, if the file is a special file.
! 8. `cvalues(8)`: size in bytes.
! 9. `cvalues(9)`: time of last access, in seconds since the epoch.
! 10. `cvalues(10)`: time of last change of contents.
! 11. `cvalues(11)`: time of last change of status.
! 12. `cvalues(12)`: preferred block size for I/O.
! 13. `cvalues(13)`: number of blocks allocated.
!
! If `cdebug` is not 0, the routine also prints a report about the file
! to the standard output. Pass 0 for no report.
!
! If the call fails, `cierr` is 1 and `cvalues` is not changed. The
! function also prints a message to the error stream.
!
! @note
! `buffer` must end with `C_NULL_CHAR`.
! @endnote
!
! Examples
!
! - [test 1](|base|System/examples/C_Stat_test_1.F90)
! - [test 2](|base|System/examples/C_Stat_test_2.F90)
!
! See also: [[C_Perm]], [[C_Getpwuid]], [[C_Getgrgid]]

INTERFACE
  SUBROUTINE C_Stat(buffer, cvalues, cierr, cdebug) &
    BIND(c, name="my_stat")
    IMPORT :: C_CHAR, C_SIZE_T, C_PTR, C_INT, C_LONG
    CHARACTER(kind=C_CHAR), INTENT(IN) :: buffer(*)
    !! path of the file, ended by `C_NULL_CHAR`
    INTEGER(C_LONG), INTENT(OUT) :: cvalues(*)
    !! receives the 13 status values, size at least 13
    INTEGER(C_INT) :: cierr
    !! 0 on success, 1 if the file status cannot be read
    INTEGER(C_INT), VALUE, INTENT(in) :: cdebug
    !! 0 for no report; any other value prints a report to the standard
    !! output
  END SUBROUTINE C_Stat
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE SystemInterface
