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
! summary: Fortran interface to the C system calls for files and
!   directories
!
! This module holds Fortran procedures that call C system routines.
! The routines work on files and directories.
!
! - Change a file: `System_Chmod`, `System_Chown`, `System_Utime`.
! - Link, rename and delete: `System_Link`, `System_Unlink`,
!   `System_Rename`, `System_Remove`.
! - Create and remove directories: `System_Mkdir`, `System_Rmdir`,
!   `System_Mkfifo`.
! - Read a directory: `System_Opendir`, `System_Readdir`,
!   `System_Rewinddir`, `System_Closedir`, `System_Dir`, `Fileglob`.
! - Work with paths: `System_Getcwd`, `System_Chdir`,
!   `System_RealPath`, `System_Setumask`.
!
! A system call hands control to the operating system.
! It is slower than a normal function call.
! The program may wait until the system call ends.
!
! @note
! Always check the return value of a system call.
! @endnote

MODULE SystemFile_Method
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_PTR
IMPLICIT NONE

PRIVATE
PUBLIC :: System_Utime
PUBLIC :: System_RealPath
PUBLIC :: System_Chown
PUBLIC :: System_Link
PUBLIC :: System_Unlink
PUBLIC :: System_Setumask
PUBLIC :: System_Chdir
PUBLIC :: System_Remove
PUBLIC :: System_Rename
PUBLIC :: System_Chmod
PUBLIC :: System_Getcwd
PUBLIC :: System_Rmdir
PUBLIC :: System_Mkfifo
PUBLIC :: System_Mkdir
PUBLIC :: System_Opendir
PUBLIC :: System_Readdir
PUBLIC :: System_Rewinddir
PUBLIC :: System_Closedir
PUBLIC :: Fileglob
PUBLIC :: System_Dir

!----------------------------------------------------------------------------
!                                                   System_Utime@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Set the access and modification times of a file
!
! Sets the access time and the modification time of the file
! `pathname`. This calls the C function `utime`.
!
! If `times` is absent, both times are set to the current time.
!
! The effective user ID of the process must match the owner of the
! file. Otherwise, the process needs write permission on the file or
! special privileges.
!
! Returns:
!   `System_Utime` : `LOGICAL` - `.TRUE.` on success
!
! Examples
!
! - [test 1](|base|System/examples/System_Utime_test_1.F90)
!
! See also: [[C_Utime]]

INTERFACE
  MODULE FUNCTION System_Utime(pathname, times)
    CHARACTER(len=*), INTENT(in) :: pathname
    !! path of the file. Trailing spaces are ignored.
    INTEGER, INTENT(in), OPTIONAL :: times(2)
    !! `times(1)` is the access time, `times(2)` the modification time.
    !! Both are in seconds since the Unix Epoch. Default is the
    !! current time.
    LOGICAL :: System_Utime
    !! `.TRUE.` on success. Otherwise `.FALSE.` and the times do not
    !! change. `System_Errno` gives the error code.
  END FUNCTION System_Utime
END INTERFACE

!----------------------------------------------------------------------------
!                                                System_RealPath@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Get the absolute path of a file
!
! Returns the absolute path of `input`. This calls the C function
! `realpath`.
!
! The result has no `.` or `..` parts and no symbolic links.
!
! If the path cannot be resolved, for example when the file does not
! exist, the result is the single character `CHAR(0)`.
!
! The routine frees the memory that `realpath` allocates.
!
! Returns:
!   `string` : `CHARACTER(:), ALLOCATABLE` - absolute path
!
! Examples
!
! - [test 1](|base|System/examples/System_Realpath_test_1.F90)
! - [test 2](|base|System/examples/System_Realpath_test_2.F90)
!
! See also: [[C_RealPath]]

INTERFACE
  MODULE FUNCTION System_Realpath(input) RESULT(string)
    CHARACTER(*), INTENT(in) :: input
    !! path to resolve. Trailing spaces are ignored.
    CHARACTER(:), ALLOCATABLE :: string
    !! absolute path, or `CHAR(0)` on failure
  END FUNCTION System_Realpath
END INTERFACE

!----------------------------------------------------------------------------
!                                                   System_Chown@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Change the owner and the group of a file
!
! Sets the owner of the file `dirname` to `owner` and its group to
! `group`. This calls the C function `chown`.
!
! Only a process with the same user ID as the file, or with special
! privileges, can change the ownership.
!
! Pass -1 for `owner` or `group` to leave that value unchanged.
!
! The function is elemental, so the arguments can be arrays.
!
! Returns:
!   `System_Chown` : `LOGICAL` - `.TRUE.` on success, `.FALSE.` on
!   failure
!
! Examples
!
! - [test 1](|base|System/examples/System_Chown_test_1.F90)
!
! See also: [[C_Chown]]

INTERFACE
  MODULE ELEMENTAL IMPURE FUNCTION System_Chown(dirname, owner, group)
    CHARACTER(*), INTENT(IN) :: dirname
    !! path of the file. Trailing spaces are ignored.
    INTEGER, INTENT(IN) :: owner
    !! user ID of the new owner
    INTEGER, INTENT(IN) :: group
    !! group ID of the new group
    LOGICAL :: System_Chown
    !! `.TRUE.` on success
  END FUNCTION System_Chown
END INTERFACE

!----------------------------------------------------------------------------
!                                                    System_Link@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Create a hard link to a file
!
! Creates a new directory entry `newname` for the existing file
! `oldname`. This calls the C function `link`.
!
! The link count of the file grows by one. Both names then refer to
! the same file.
!
! If `oldname` names a directory, the call fails unless the process has
! special privileges.
!
! @note
! Many systems do not allow links between file systems.
! @endnote
!
! Returns:
!   `ierr` : `INTEGER` - 0 on success, -1 on failure
!
! Examples
!
! - [test 1](|base|System/examples/System_Link_test_1.F90)
!
! See also: [[C_Link]], [[System_Unlink]]

INTERFACE
  MODULE ELEMENTAL IMPURE FUNCTION System_Link(oldname, newname) RESULT(ierr)
    CHARACTER(len=*), INTENT(IN) :: oldname
    !! path of the existing file. Trailing spaces are ignored.
    CHARACTER(len=*), INTENT(IN) :: newname
    !! path of the new link. Trailing spaces are ignored.
    INTEGER :: ierr
    !! 0 on success. On failure it is -1 and no link is created.
    !! `System_Errno` gives the error code.
  END FUNCTION System_Link
END INTERFACE

!----------------------------------------------------------------------------
!                                                  System_Unlink@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Remove a directory entry of a file
!
! Removes the link `fname` to a file. This calls the C function
! `unlink`.
!
! If `fname` is a symbolic link, the function removes the link and
! keeps its target.
!
! The system frees the file when its last link is gone and no process
! has it open. If a process still has the file open, the system frees
! it after the process closes it.
!
! @note
! `fname` should not name a directory.
! @endnote
!
! Returns:
!   `ierr` : `INTEGER` - 0 on success, -1 on failure
!
! Examples
!
! - [test 1](|base|System/examples/System_Unlink_test_1.F90)
!
! See also: [[C_Unlink]], [[System_Link]], [[System_Remove]]

INTERFACE
  MODULE ELEMENTAL IMPURE FUNCTION System_Unlink(fname) RESULT(ierr)
    CHARACTER(len=*), INTENT(in) :: fname
    !! path of the link to remove. Trailing spaces are ignored.
    INTEGER :: ierr
    !! 0 on success. On failure it is -1 and the file does not change.
    !! `System_Errno` gives the error code.
  END FUNCTION System_Unlink
END INTERFACE

!----------------------------------------------------------------------------
!                                                 System_Setumask@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Set the file mode creation mask
!
! Sets the file mode creation mask (umask) of the program to
! `Umask_Value`. It returns the previous mask.
!
! The mask applies to files and directories the program creates later.
! The system clears the bits of the mask from their permissions.
!
! To restore the old mask, call this function again with the returned
! value.
!
! @note
! The system uses only the permission bits of `Umask_Value`.
! @endnote
!
! Returns:
!   `Old_Umask` : `INTEGER` - previous mask
!
! Examples
!
! - [test 1](|base|System/examples/System_Setumask_test_1.F90)
!
! See also: [[System_Getumask]]

INTERFACE
  MODULE FUNCTION System_Setumask(Umask_Value) RESULT(Old_Umask)
    INTEGER, INTENT(in) :: Umask_Value
    !! new mask, for example `INT(O"022")`
    INTEGER :: Old_Umask
    !! the previous mask
  END FUNCTION System_Setumask
END INTERFACE

!----------------------------------------------------------------------------
!                                                   System_Chdir@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Change the working directory
!
! Makes the directory `path` the current working directory of the
! program. This calls the C function `chdir`.
!
! Relative paths, those not starting with `/`, start from the current
! working directory.
!
! The routine gives no error message. Pass `err` to check the result.
!
! Examples
!
! - [test 1](|base|System/examples/System_Chdir_test_1.F90)
!
! See also: [[C_Chdir]], [[System_Getcwd]]

INTERFACE
  MODULE SUBROUTINE System_Chdir(path, err)
    CHARACTER(len=*), INTENT(IN) :: path
    !! path of the new directory. Trailing spaces are ignored.
    INTEGER, OPTIONAL, INTENT(OUT) :: err
    !! 0 on success. On failure it is -1 and the directory does not
    !! change. `System_Errno` gives the error code.
  END SUBROUTINE System_Chdir
END INTERFACE

!----------------------------------------------------------------------------
!                                                  System_Remove@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Remove a file
!
! Removes the file `path`. This calls the C function `remove`.
!
! Fortran has no statement to remove a file by name. Use this function
! for files you may delete.
!
! The function is elemental, so `path` can be an array.
!
! Returns:
!   `err` : `INTEGER(C_INT)` - 0 on success, non-zero on failure
!
! Examples
!
! - [test 1](|base|System/examples/System_Remove_test_1.F90)
!
! See also: [[C_Remove]]

INTERFACE
  MODULE ELEMENTAL IMPURE FUNCTION System_Remove(path) RESULT(err)
    CHARACTER(*), INTENT(in) :: path
    !! path of the file. Trailing spaces are ignored.
    INTEGER(C_INT) :: err
    !! 0 on success. Otherwise `System_Errno` gives the error code.
  END FUNCTION System_Remove
END INTERFACE

!----------------------------------------------------------------------------
!                                                 System_Rename@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Rename a file
!
! Renames the file `input` to `output`. This calls the C function
! `rename`.
!
! If `output` exists, it is replaced.
!
! @note
! Both names must be on the same device.
! @endnote
!
! @warning
! Do not rename a file while the program has it open.
! @endwarning
!
! Returns:
!   `ierr` : `INTEGER` - 0 on success, non-zero on failure
!
! Examples
!
! - [test 1](|base|System/examples/System_Rename_test_1.F90)
!
! See also: [[C_Rename]]

INTERFACE
  MODULE FUNCTION System_Rename(input, output) RESULT(ierr)
    CHARACTER(*), INTENT(IN) :: input, output
    !! `input` is the name of the existing file. `output` is its new name.
    !! Trailing spaces have no effect.
    INTEGER :: ierr
    !! 0 on success. Otherwise `System_Errno` gives the error code.
  END FUNCTION System_Rename
END INTERFACE

!----------------------------------------------------------------------------
!                                                   System_Chmod@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Change the permission mode of a file
!
! Changes the permission bits of the file `filename` to `mode`.
! This calls the C function `chmod`.
!
! The mode also holds the `S_ISUID`, `S_ISGID` and `S_ISVTX` bits.
! The constants are defined in `<sys/stat.h>`.
!
! The effective user ID of the process must match the owner of the
! file, or the process needs sufficient privileges.
!
! @note
! If the process lacks privileges and the file group does not match the
! process group, the system may clear `S_ISGID` on a regular file.
! @endnote
!
! Returns:
!   `ierr` : `INTEGER` - 0 on success, -1 on failure
!
! Examples
!
! - [test 1](|base|System/examples/System_Chmod_test_1.F90)
!
! See also: [[C_Chmod]]

INTERFACE
  MODULE FUNCTION System_Chmod(filename, mode) RESULT(ierr)
    CHARACTER(*), INTENT(IN) :: filename
    !! path of the file. Trailing spaces are ignored.
    INTEGER, VALUE, INTENT(IN) :: mode
    !! new permission mode, for example `INT(O"644")`
    INTEGER :: ierr
    !! 0 on success. On failure it is -1 and the mode does not change.
    !! `System_Errno` gives the error code.
  END FUNCTION System_Chmod
END INTERFACE

!----------------------------------------------------------------------------
!                                                  System_Getcwd@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Get current working directory
!
! Returns the absolute path of the current working directory.
! The path has no `.` or `..` parts and no symbolic links.
!
! If the call fails, `output` is empty and `ierr` is `-1`.
! Paths longer than 4096 characters make the call fail.
!
! Examples
!
! - [test 1](|base|System/examples/System_Getcwd_test_1.F90)
!
! See also: [[System_Chdir]]

INTERFACE
  MODULE SUBROUTINE System_Getcwd(output, ierr)
    CHARACTER(len=:), ALLOCATABLE, INTENT(out) :: output
    !! absolute path of the current working directory
    INTEGER, INTENT(out) :: ierr
    !! 0 on success, `-1` on failure
  END SUBROUTINE System_Getcwd
END INTERFACE

!----------------------------------------------------------------------------
!                                                   System_Rmdir@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Remove an empty directory
!
! Removes the directory `dirname`.
! The directory must be empty.
!
! If the call fails, `err` holds the error number of the system.
!
! Returns:
!   `err` : `INTEGER(C_INT)` - 0 on success, else the error number
!
! Examples
!
! - [test 1](|base|System/examples/System_Rmdir_test_1.F90)
!
! See also: [[System_Mkdir]]

INTERFACE
  MODULE FUNCTION System_Rmdir(dirname) RESULT(err)
    CHARACTER(*), INTENT(IN) :: dirname
    !! name of the directory to remove
    INTEGER(C_INT) :: err
    !! 0 on success, otherwise the error number of the system
  END FUNCTION System_Rmdir
END INTERFACE

!----------------------------------------------------------------------------
!                                                  System_Mkfifo@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Create a named pipe (FIFO)
!
! Creates a named pipe, also called a FIFO, at `pathname`.
! A FIFO lets two unrelated processes exchange data.
! It stays in the file system until someone removes it.
!
! The permission bits of the FIFO come from `mode`.
! The process file creation mask can remove some of them.
! If `pathname` already exists, the call fails.
!
! Build `mode` from the permission constants, combined with `IANY`.
!
! - User: `R_USR`, `W_USR`, `X_USR` (read, write, execute).
! - Group: `R_GRP`, `W_GRP`, `X_GRP`.
! - Others: `R_OTH`, `W_OTH`, `X_OTH`.
!
! The shortcut constants are also available.
!
! - `RWX_U`, `RWX_G`, `RWX_O`: read, write and execute for the user,
!   the group and the others.
! - `DEFFILEMODE`: octal `0666`.
! - `ACCESSPERMS`: octal `0777`.
!
! These calls give the user full access and nobody else any.
!
! - `err = System_Mkfifo("myfile", IANY([R_USR, W_USR, X_USR]))`
! - `err = System_Mkfifo("myfile", RWX_U)`
!
! Returns:
!   `err` : `INTEGER` - 0 on success, -1 on failure
!
! Examples
!
! - [test 1](|base|System/examples/System_Mkfifo_test_1.F90)

INTERFACE
  MODULE FUNCTION System_Mkfifo(pathname, mode) RESULT(err)
    CHARACTER(*), INTENT(IN) :: pathname
    !! path of the FIFO to create
    INTEGER, INTENT(IN) :: mode
    !! permission bits of the FIFO
    INTEGER :: err
    !! 0 on success, `-1` on failure; no FIFO is created on failure
  END FUNCTION System_Mkfifo
END INTERFACE

!----------------------------------------------------------------------------
!                                                   System_Mkdir@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Create a directory
!
! Creates the directory `dirname` with the permissions in `mode`.
! The process file creation mask can remove some of these permissions.
!
! If `dirname` contains a `/`, the routine also creates the missing
! parent directories, like `mkdir -p`.
! Parents get the same `mode`.
!
! Build `mode` from the permission constants, combined with `IANY`.
!
! - User: `R_USR`, `W_USR`, `X_USR` (read, write, execute).
! - Group: `R_GRP`, `W_GRP`, `X_GRP`.
! - Others: `R_OTH`, `W_OTH`, `X_OTH`.
!
! The shortcut constants are also available.
!
! - `RWX_U`, `RWX_G`, `RWX_O`: read, write and execute for the user,
!   the group and the others.
! - `DEFFILEMODE`: octal `0666`.
! - `ACCESSPERMS`: octal `0777`.
!
! These two calls give the user full access and nobody else any.
!
! - `ierr = System_Mkdir("mydir", IANY([R_USR, W_USR, X_USR]))`
! - `ierr = System_Mkdir("mydir", RWX_U)`
!
! @note
! With a `/` in `dirname`, the routine ignores errors of the parent
! directories. `ierr` reports only the last directory.
! @endnote
!
! Returns:
!   `ierr` : `INTEGER` - 0 on success, -1 on failure
!
! Examples
!
! - [test 1](|base|System/examples/System_Mkdir_test_1.F90)
!
! See also: [[System_Rmdir]]

INTERFACE
  MODULE FUNCTION System_Mkdir(dirname, mode) RESULT(ierr)
    CHARACTER(len=*), INTENT(in) :: dirname
    !! name of the directory to create
    INTEGER, INTENT(in) :: mode
    !! permission bits of the new directory
    INTEGER :: ierr
    !! 0 on success, non-zero otherwise
  END FUNCTION System_Mkdir
END INTERFACE

!----------------------------------------------------------------------------
!                                                 System_Opendir@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: open directory stream by calling opendir
!
! Opens the directory `dirname` as a directory stream.
! The stream starts at the first entry of the directory.
!
! If the directory cannot be opened, `dir` is not associated and
! `ierr` is `-1`. The routine prints nothing.
! Typical causes are a missing directory or a missing permission.
!
! Examples
!
! - [test 1](|base|System/examples/System_Opendir_test_1.F90)
!
! See also: [[System_Readdir]], [[System_Rewinddir]], [[System_Closedir]]

INTERFACE
  MODULE SUBROUTINE System_Opendir(dirname, dir, ierr)
    CHARACTER(len=*), INTENT(IN) :: dirname
    !! name of the directory to open
    TYPE(C_PTR), INTENT(INOUT) :: dir
    !! directory stream, not associated if the call failed
    INTEGER, INTENT(OUT) :: ierr
    !! 0 on success, `-1` if the directory could not be opened
  END SUBROUTINE System_Opendir
END INTERFACE

!----------------------------------------------------------------------------
!                                                 System_Readdir@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Read a directory
!
! Returns the name of the next entry of a directory stream.
! Each call moves the stream on by one entry.
!
! The entries `.` and `..` are returned like other entries.
! At the end of the stream, `filename` is empty and `ierr` is `-1`.
! If reading fails, `filename` is empty and `ierr` is the positive
! system error number, so an error differs from the end of the stream.
!
! Examples
!
! - [test 1](|base|System/examples/System_Readdir_test_1.F90)
!
! See also: [[System_Opendir]], [[System_Rewinddir]]

INTERFACE
  MODULE SUBROUTINE System_Readdir(dir, filename, ierr)
    TYPE(C_PTR), VALUE :: dir
    !! directory stream opened by `System_Opendir`
    CHARACTER(len=:), INTENT(out), ALLOCATABLE :: filename
    !! name of the entry, empty at the end of the stream
    INTEGER, INTENT(out) :: ierr
    !! 0 on success, `-1` at the end of the stream, a positive error
    !! number on failure
  END SUBROUTINE System_Readdir
END INTERFACE

!----------------------------------------------------------------------------
!                                               System_Rewinddir@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Rewind directory stream
!
! Moves an open directory stream back to its first entry.
! The next call to `System_Readdir` then returns the first entry again.
!
! Examples
!
! - [test 1](|base|System/examples/System_Rewinddir_test_1.F90)
!
! See also: [[System_Opendir]], [[System_Readdir]]

INTERFACE
  MODULE SUBROUTINE System_Rewinddir(dir)
    TYPE(C_PTR), VALUE :: dir
    !! directory stream opened by `System_Opendir`
  END SUBROUTINE System_Rewinddir
END INTERFACE

!----------------------------------------------------------------------------
!                                                 System_Closedir@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Close a directory stream by calling closedir
!
! Closes the directory stream `dir`.
! After the call, `dir` no longer points to a valid stream.
!
! The call can fail in two cases.
!
! - `EBADF`: `dir` does not refer to an open directory stream.
! - `EINTR`: a signal interrupted the call.
!
! @note
! If `ierr` is absent and the call fails, the routine prints a message
! on `stderr` and stops the program with `ERROR STOP`. If `ierr` is
! present, it prints nothing.
! @endnote
!
! Examples
!
! - [test 1](|base|System/examples/System_Closedir_test_1.F90)
!
! See also: [[System_Opendir]]

INTERFACE
  MODULE SUBROUTINE System_Closedir(dir, ierr)
    TYPE(C_PTR), VALUE :: dir
    !! directory stream opened by `System_Opendir`
    INTEGER, INTENT(out), OPTIONAL :: ierr
    !! 0 on success, non-zero if the call failed
  END SUBROUTINE System_Closedir
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Fileglob@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Expand a filename pattern into a list of filenames
!
! Expands `glob` into the list of matching filenames.
! It runs the shell command `ls -d` and reads its output.
! It writes a temporary file in `/tmp` and deletes it afterwards.
!
! @note
! This routine needs a shell and `ls`, so it is not portable.
! @endnote
!
! The pattern can have any length.
! If no file matches, or the temporary file cannot be opened,
! `list` has size 0.
!
! @note
! `list` is allocated by this routine.
! The caller must deallocate it.
! The routine does not deallocate an associated `list` on entry.
! Deallocate a previous list before the call, or it leaks.
! @endnote
!
! @warning
! `glob` goes to the shell without quotes, so the shell expands it.
! Characters such as `;`, `|` or `$( )` run commands.
! Do not pass a pattern from an untrusted source.
! @endwarning
!
! Examples
!
! - [test 1](|base|System/examples/Fileglob_test_1.F90)
! - [test 2](|base|System/examples/Fileglob_test_2.F90)

INTERFACE
  MODULE SUBROUTINE Fileglob(glob, list)
    CHARACTER(*), INTENT(IN) :: glob
    !! pattern for the filenames, for example `*.txt`
    CHARACTER(*), POINTER, INTENT(INOUT) :: list(:)
    !! list of matching filenames, allocated by the routine
  END SUBROUTINE Fileglob
END INTERFACE

!----------------------------------------------------------------------------
!                                                     System_Dir@FileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Return filenames in a directory matching specific wildcard strings
!
! Returns the names of the entries in a directory that match a
! wildcard pattern.
! The pattern follows the rules of `Matchw`.
! It defaults to `"*"`, which matches every name.
!
! If the directory cannot be opened, the result is an empty array.
!
! @note
! Blanks fill each name up to the length of the longest name.
! The result does not keep the trailing blanks of a file name.
! @endnote
!
! Returns:
!   `System_Dir` : `CHARACTER(:), ALLOCATABLE` - matching names, size 0
!   if the directory cannot be opened
!
! Examples
!
! - [test 1](|base|System/examples/System_Dir_test_1.F90)
! - [test 2](|base|System/examples/System_Dir_test_2.F90)

INTERFACE
  MODULE FUNCTION System_Dir(directory, pattern)
    CHARACTER(*), INTENT(IN), OPTIONAL :: directory
    !! name of the directory to search, default is `"."`
    CHARACTER(*), INTENT(IN), OPTIONAL :: pattern
    !! wildcard pattern, default is `"*"`.
    !! `"*"` matches any string and `"?"` matches any single character.
    CHARACTER(:), ALLOCATABLE :: System_Dir(:)
    !! matching names, right-padded to the length of the longest name
  END FUNCTION System_Dir
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE SystemFile_Method
