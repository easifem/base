! This module is mainly taken from the source:
! https://github.com/urbanjost/M_system.
! The original name of the program has been changed
! from M_SYSTEM to System_Method.
! This is to confirm to the coding sytles of easifem.
! Original program has been re-organized into module and submodule.
! If you are using easifem for getting methods defined in this
! module, then please use M_System module by using the above link.
! We would like to thank the original author Urban Jost for creating
! This useful module.

!> author: John S. Urban
! date: 2026-02-04
! summary: Fortran interface to the C system calls for the process,
!   the machine and the user
!
! This module holds Fortran procedures that call C system routines.
! The routines give information about the process, the machine and the
! user.
!
! - Process time and errors: `System_cpu_Time`, `System_Perror`,
!   `System_Getumask`.
! - Machine: `System_Uname`, `System_Gethostname`.
! - User and group: `System_Getlogin`, `System_Getpwuid`,
!   `System_Getgrgid`.
! - Files: `System_Stat`, `System_Perm`.
!
! The module also exports the integer kind `mode_t`, which is
! [[SystemOptions]] `System_mode_t` under another name.
! It is the kind of the file mode arguments.
!
! A system call hands control to the operating system.
! It is slower than a normal function call.
! The program may wait until the system call ends.
!
! @note
! Always check the return value of a system call.
! @endnote

MODULE SystemProcess_Method
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT
USE GlobalData, ONLY: INT64
USE SystemOptions, ONLY: mode_t => System_mode_t
IMPLICIT NONE

PRIVATE

PUBLIC :: System_Perror
PUBLIC :: System_Stat
!! call stat(3c) to determine system information of file by name
PUBLIC :: System_Perm
!! create string representing file permission and type
PUBLIC :: System_Getumask
PUBLIC :: System_cpu_Time
PUBLIC :: System_Uname
PUBLIC :: System_Gethostname
PUBLIC :: System_Getlogin
PUBLIC :: System_Getpwuid
PUBLIC :: System_Getgrgid

PUBLIC :: mode_t
!! Integer kind of the C type `mode_t`; the same constant as
!! `SystemOptions:System_mode_t`, exported here under its old name.
INTEGER(kind=C_INT), BIND(c, name="FHOST_NAME_MAX") :: HOST_NAME_MAX
!! Largest host name length in bytes. It is the C variable
!! `FHOST_NAME_MAX`, set in `System_Method.c`. The module keeps it private.

!----------------------------------------------------------------------------
!                                                 System_Cpu_Time@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Get the processor time used by the current process
!
! Returns the processor time used so far by the current process.
! The time is split into user time and system time.
! The total is the sum of the two.
! All times are in seconds. The routine converts clock ticks with the
! tick rate of the system, `sysconf(_SC_CLK_TCK)`.
!
! Examples
!
! - [test 1](|base|System/examples/System_Cpu_Time_test_1.F90)
! - [test 2](|base|System/examples/System_Cpu_Time_test_2.F90)

INTERFACE
  MODULE SUBROUTINE System_Cpu_Time(total, user, system)
    REAL, INTENT(OUT) :: user, system, total
    !! `total` is the total processor time, `user + system`.
    !! `user` is the processor user time.
    !! `system` is the processor system time.
  END SUBROUTINE System_Cpu_Time
END INTERFACE

!----------------------------------------------------------------------------
!                                                 System_Getumask@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Get the current file creation mask (umask)
!
! Returns the file creation mask of the current process.
! The mask decides which permission bits are removed from new files.
!
! The system call `umask` can only set a mask and return the old one.
! This function sets the mask to 0, reads the old value, and then
! restores it.
!
! @warning
! The mask is briefly 0 during the call.
! This is not safe if other threads create files at the same time.
! @endwarning
!
! Returns:
!   `Umask_Value` : `INTEGER` - current mask
!
! Examples
!
! - [test 1](|base|System/examples/System_Getumask_test_1.F90)

INTERFACE
  MODULE FUNCTION System_Getumask() RESULT(Umask_Value)
    INTEGER :: Umask_Value
    !! the current file creation mask
  END FUNCTION System_Getumask
END INTERFACE

!----------------------------------------------------------------------------
!                                                    System_Perror@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Print the message for the last C error on stderr
!
! Prints the message for the current value of the C variable `errno`
! on `stderr`.
! The output is `prefix`, a colon, a space, and the system message.
!
! The routine flushes the Fortran units for standard error, output and
! input before it prints.
!
! Examples
!
! - [test 1](|base|System/examples/System_Perror_test_1.F90)

INTERFACE
  MODULE SUBROUTINE System_Perror(prefix)
    CHARACTER(len=*), INTENT(IN) :: prefix
    !! text printed before the system message
  END SUBROUTINE System_Perror
END INTERFACE

!----------------------------------------------------------------------------
!                                                    System_Uname@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Get information about the current operating system
!
! Returns one item of system information as a string.
! The argument `WHICH` selects the item.
! These values are supported:
!
! - `s` returns the kernel name.
! - `r` returns the kernel release.
! - `v` returns the kernel version.
! - `n` returns the network node host name.
! - `m` returns the machine hardware name.
! - `T` is a test mode that prints all items in the order `s r v n m`.
!
! The test mode `T` sets `NAMEOUT` to blanks.
! Any other selector prints a message and sets `NAMEOUT` to `UNKNOWN`.
!
! If the result is longer than `NAMEOUT`, the routine keeps only the
! first `LEN(NAMEOUT)` characters. A shorter result is padded with
! blanks.
!
! Examples
!
! - [test 1](|base|System/examples/System_Uname_test_1.F90)
! - [test 2](|base|System/examples/System_Uname_test_2.F90)

INTERFACE
  MODULE SUBROUTINE System_Uname(WHICH, NAMEOUT)
    CHARACTER(KIND=C_CHAR), INTENT(IN) :: WHICH
    !! selector character: `s`, `r`, `v`, `n`, `m` or `T`
    CHARACTER(*), INTENT(OUT) :: NAMEOUT
    !! the requested information
  END SUBROUTINE System_Uname
END INTERFACE

!----------------------------------------------------------------------------
!                                             System_Gethostname@Getmethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Get the standard host name of the current machine
!
! Returns the host name without trailing blanks in `NAME`.
! The error flag `IERR` is 0 on success and -1 on failure.
! The buffer holds names up to the system limit `HOST_NAME_MAX`
! (255 when the system does not define it).
!
! Examples
!
! - [test 1](|base|System/examples/System_Gethostname_test_1.F90)
! - [test 2](|base|System/examples/System_Gethostname_test_2.F90)

INTERFACE
  MODULE SUBROUTINE System_Gethostname(NAME, IERR)
    CHARACTER(:), ALLOCATABLE, INTENT(OUT) :: NAME
    !! the host name
    INTEGER, INTENT(OUT) :: IERR
    !! error flag; 0 on success, -1 on failure
  END SUBROUTINE System_Gethostname
END INTERFACE

!----------------------------------------------------------------------------
!                                                 System_Getlogin@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Get the login name of the current user
!
! Returns the user name of the login activity of the controlling
! terminal of the current process.
!
! If the system cannot give this name, the function returns the user
! name of the effective user ID of the process.
!
! The login name can differ from the names of the real and effective
! user IDs.
! Use `System_Getpwuid(System_Getuid())` for the real user ID.
! Use `System_Getpwuid(System_Geteuid())` for the effective user ID.
!
! Returns:
!   `fname` : `CHARACTER(:), ALLOCATABLE` - login name
!
! Examples
!
! - [test 1](|base|System/examples/System_Getlogin_test_1.F90)
!
! See also: [[System_Getpwuid]]

INTERFACE
  MODULE FUNCTION System_Getlogin() RESULT(fname)
    CHARACTER(:), ALLOCATABLE :: fname
    !! the login name, or the name of the effective user
  END FUNCTION System_Getlogin
END INTERFACE

!----------------------------------------------------------------------------
!                                                      System_Perm@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Get the file type and permissions as a string
!
! Converts the file `mode` into a string.
! The string has 14 characters, for example `-rwxr-xr-x ---`.
! The first character is the file type, as in [[C_Perm]]: `-`, `d`,
! `l`, `b`, `c`, `p`, `s` (socket) or `?`.
! The next nine characters are the permissions.
! After a blank, `U`, `G` and `S` mark the set-user-ID, set-group-ID and
! sticky bits.
!
! The input `mode` can be an integer of any kind.
! The third value of [[System_Stat]] gives such a mode.
!
! Returns:
!   `perms` : `CHARACTER(:), ALLOCATABLE` - type and permissions
!
! Examples
!
! - [test 1](|base|System/examples/System_Perm_test_1.F90)
!
! See also: [[System_Stat]]

INTERFACE
  MODULE FUNCTION System_Perm(mode) RESULT(perms)
    CLASS(*), INTENT(IN) :: mode
    !! file mode; an integer of any kind
    CHARACTER(len=:), ALLOCATABLE :: perms
    !! the type and permission string, like the output of `ls -l`
  END FUNCTION System_Perm
END INTERFACE

!----------------------------------------------------------------------------
!                                                 System_Getgrgid@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Get the group name that belongs to a group ID
!
! Returns the name of the group with the given group ID `gid`.
! If no group matches, the function returns an empty string.
! It prints nothing. A name longer than 4096 characters is cut.
!
! Returns:
!   `gname` : `CHARACTER(:), ALLOCATABLE` - group name
!
! Examples
!
! - [test 1](|base|System/examples/System_Getgrgid_test_1.F90)

INTERFACE
  MODULE FUNCTION System_Getgrgid(gid) RESULT(gname)
    CLASS(*), INTENT(IN) :: gid
    !! group ID to look up; an integer of any kind
    CHARACTER(len=:), ALLOCATABLE :: gname
    !! the group name; empty if no group matches
  END FUNCTION System_Getgrgid
END INTERFACE

!----------------------------------------------------------------------------
!                                                  System_Getpwuid@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Get the user name that belongs to a user ID
!
! Returns the name of the user with the given user ID `uid`.
! If no user matches, the function returns an empty string.
! It prints nothing. A name longer than 4096 characters is cut.
!
! Returns:
!   `uname` : `CHARACTER(:), ALLOCATABLE` - user name
!
! Examples
!
! - [test 1](|base|System/examples/System_Getpwuid_test_1.F90)

INTERFACE
  MODULE FUNCTION System_Getpwuid(uid) RESULT(uname)
    CLASS(*), INTENT(IN) :: uid
    !! user ID to look up; an integer of any kind
    CHARACTER(:), ALLOCATABLE :: uname
    !! the user name; empty if no user matches
  END FUNCTION System_Getpwuid
END INTERFACE

!----------------------------------------------------------------------------
!                                                      System_Stat@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Get status information about a file
!
! Fills `values` with information about the file `pathname`.
! You need no permission on the file itself.
! You need search permission on every directory in the path.
!
! The routine follows symbolic links.
! On failure it prints a message on `stderr` and sets `ierr` to 1.
! Then all elements of `values` are 0.
!
! The elements of `values` are:
!
! | Index | Meaning |
! |-------|---------|
! | 1  | Device ID |
! | 2  | Inode number |
! | 3  | File mode |
! | 4  | Number of links |
! | 5  | Owner user ID |
! | 6  | Owner group ID |
! | 7  | Device ID, if the file is a special file |
! | 8  | File size in bytes |
! | 9  | Last access time, Unix epoch time in seconds |
! | 10 | Last modification time, Unix epoch time in seconds |
! | 11 | Last status change time, Unix epoch time in seconds |
! | 12 | Preferred I/O block size, -1 if not available |
! | 13 | Number of blocks allocated, -1 if not available |
!
! @note
! Not all elements are meaningful on every system.
! An element that does not apply is returned as `0`.
! @endnote
!
! Examples
!
! - [test 1](|base|System/examples/System_Stat_test_1.F90)
! - [test 2](|base|System/examples/System_Stat_test_2.F90)
!
! See also: [[System_Perm]]

INTERFACE
  MODULE SUBROUTINE System_Stat(pathname, values, ierr)
    CHARACTER(*), INTENT(IN) :: pathname
    !! path of the file or directory
    INTEGER(INT64), INTENT(OUT) :: values(13)
    !! the 13 status values, see the table above
    INTEGER, OPTIONAL, INTENT(OUT) :: ierr
    !! error flag; 0 on success, 1 on failure
  END SUBROUTINE System_Stat
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE SystemProcess_Method
