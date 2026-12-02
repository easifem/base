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
! summary: Tests existence, access and type of a pathname
!
! This module tells whether a path exists, whether the process can
! access it, and what kind of file it is.
! Each routine calls the C system library.
!
! 1. [[SystemEnquiry_Method:System_Access]] tests existence and access.
! 2. [[SystemEnquiry_Method:System_Isdir]] tests for a directory.
! 3. [[SystemEnquiry_Method:System_Islnk]] tests for a symbolic link.
! 4. [[SystemEnquiry_Method:System_Isreg]] tests for a regular file.
! 5. [[SystemEnquiry_Method:System_Isblk]] tests for a block device.
! 6. [[SystemEnquiry_Method:System_Ischr]] tests for a character device.
! 7. [[SystemEnquiry_Method:System_Isfifo]] tests for a fifo.
! 8. [[SystemEnquiry_Method:System_Issock]] tests for a socket.
!
! The module is based on the project `M_system` by Urban Jost, at
! https://github.com/urbanjost/M_system.

MODULE SystemEnquiry_Method
USE ISO_C_BINDING, ONLY: C_FLOAT, C_INT, C_CHAR
USE ISO_C_BINDING, ONLY: C_PTR, C_F_POINTER, C_NULL_CHAR, C_NULL_PTR
USE ISO_C_BINDING, ONLY: C_LONG, C_SHORT, C_FUNPTR

IMPLICIT NONE

PRIVATE

PUBLIC :: System_Access
!! determine filename access or existence
PUBLIC :: System_Isdir
!! determine if filename is a directory
PUBLIC :: System_Islnk
!! determine if filename is a link
PUBLIC :: System_Isreg
!! determine if filename is a regular file
PUBLIC :: System_Isblk
!! determine if filename is a block device
PUBLIC :: System_Ischr
!! determine if filename is a character device
PUBLIC :: System_Isfifo
!! determine if filename is a fifo - named pipe
PUBLIC :: System_Issock
!! determine if filename is a socket

!----------------------------------------------------------------------------
!                                               System_Access@EnquiryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Checks if a pathname exists or can be accessed
!
! Tests `pathname` for the access given by `amode`.
! The test uses the real user ID and the real group ID of the process.
! It does not use the effective IDs.
!
! `amode` is one of these values, or a sum of several of them.
!
! - `F_OK` tests that the path exists.
! - `R_OK` tests read permission.
! - `W_OK` tests write permission.
! - `X_OK` tests execute permission.
!
! Trailing spaces in `pathname` are ignored.
! The function is elemental, so `pathname` and `amode` can be arrays.
!
! Returns:
!   `.TRUE.` if every requested access is granted. Otherwise `.FALSE.`.
!   An error, such as a missing path, also gives `.FALSE.`.
!
! Examples
!
! - [test 1](|base|System/examples/System_Access_test_1.F90)

INTERFACE
  MODULE ELEMENTAL IMPURE FUNCTION System_Access(pathname, amode)
    CHARACTER(len=*), INTENT(IN) :: pathname
    !! path to test; trailing spaces have no effect
    INTEGER, INTENT(IN) :: amode
    !! `F_OK`, `R_OK`, `W_OK`, `X_OK`, or a sum of them
    LOGICAL :: System_Access
    !! `.TRUE.` if the process has the requested access
  END FUNCTION System_Access
END INTERFACE

!----------------------------------------------------------------------------
!                                               System_Issock@EnquiryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Checks if a pathname is a socket
!
! Checks if `pathname` names a socket.
! Trailing spaces in `pathname` are ignored.
!
! Returns:
!   `.TRUE.` if the path is a socket. Otherwise `.FALSE.`.
!
! Examples
!
! - [test 1](|base|System/examples/System_Issock_test_1.F90)
!
! See also: [[System_Isfifo]]

INTERFACE
  MODULE FUNCTION System_Issock(pathname)
    CHARACTER(*), INTENT(IN) :: pathname
    !! path to test; trailing spaces have no effect
    LOGICAL :: System_Issock
    !! `.TRUE.` if the path is a socket; `.FALSE.` if it does not exist
  END FUNCTION System_Issock
END INTERFACE

!----------------------------------------------------------------------------
!                                               System_Isfifo@EnquiryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Checks if a pathname is a fifo
!
! Checks if `pathname` names a fifo, also called a named pipe.
! Trailing spaces in `pathname` are ignored.
!
! Returns:
!   `.TRUE.` if the path is a fifo. Otherwise `.FALSE.`.
!
! Examples
!
! - [test 1](|base|System/examples/System_Isfifo_test_1.F90)
!
! See also: [[System_Issock]]

INTERFACE
  MODULE ELEMENTAL IMPURE FUNCTION System_Isfifo(pathname)
    CHARACTER(len=*), INTENT(in) :: pathname
    !! path to test; trailing spaces have no effect
    LOGICAL :: System_Isfifo
    !! `.TRUE.` if the path is a fifo; `.FALSE.` if it does not exist
  END FUNCTION System_Isfifo
END INTERFACE

!----------------------------------------------------------------------------
!                                                System_Ischr@EnquiryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Checks if a pathname is a character device
!
! Checks if `pathname` names a character device.
! Trailing spaces in `pathname` are ignored.
!
! Returns:
!   `.TRUE.` if the path is a character device. Otherwise `.FALSE.`.
!
! Examples
!
! - [test 1](|base|System/examples/System_Ischr_test_1.F90)
!
! See also: [[System_Isblk]]

INTERFACE
  MODULE ELEMENTAL IMPURE FUNCTION System_Ischr(pathname)
    CHARACTER(*), INTENT(IN) :: pathname
    !! path to test; trailing spaces have no effect
    LOGICAL :: System_Ischr
    !! `.TRUE.` for a character device; `.FALSE.` if it does not exist
  END FUNCTION System_Ischr
END INTERFACE

!----------------------------------------------------------------------------
!                                                System_Isreg@EnquiryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Checks if a pathname is a regular file
!
! Checks if `pathname` names a regular file.
! Trailing spaces in `pathname` are ignored.
!
! Returns:
!   `.TRUE.` if the path is a regular file. Otherwise `.FALSE.`.
!
! Examples
!
! - [test 1](|base|System/examples/System_Isreg_test_1.F90)
!
! See also: [[System_Isdir]], [[System_Islnk]]

INTERFACE
  MODULE ELEMENTAL impure FUNCTION System_Isreg(pathname)
    CHARACTER(*), INTENT(IN) :: pathname
    !! path to test; trailing spaces have no effect
    LOGICAL :: System_Isreg
    !! `.TRUE.` for a regular file; `.FALSE.` if it does not exist
  END FUNCTION System_Isreg
END INTERFACE

!----------------------------------------------------------------------------
!                                                 System_Islnk@EnquiryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Checks if a pathname is a symbolic link
!
! Checks if `pathname` names a symbolic link.
! Trailing spaces in `pathname` are ignored.
!
! Returns:
!   `.TRUE.` if the path is a symbolic link. Otherwise `.FALSE.`.
!
! Examples
!
! - [test 1](|base|System/examples/System_Islnk_test_1.F90)
!
! See also: [[System_Isreg]], [[System_Isdir]]

INTERFACE
  MODULE ELEMENTAL IMPURE FUNCTION System_Islnk(pathname)
    CHARACTER(len=*), INTENT(in) :: pathname
    !! path to test; trailing spaces have no effect
    LOGICAL :: System_Islnk
    !! `.TRUE.` for a symbolic link; `.FALSE.` if it does not exist
  END FUNCTION System_Islnk
END INTERFACE

!----------------------------------------------------------------------------
!                                                System_Isblk@EnquiryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Checks if a pathname is a block device
!
! Checks if `pathname` names a block device.
! Trailing spaces in `pathname` are ignored.
!
! Returns:
!   `.TRUE.` if the path is a block device. Otherwise `.FALSE.`.
!
! Examples
!
! - [test 1](|base|System/examples/System_Isblk_test_1.F90)
!
! See also: [[System_Ischr]]

INTERFACE
  MODULE ELEMENTAL IMPURE FUNCTION System_Isblk(pathname)
    CHARACTER(*), INTENT(IN) :: pathname
    !! path to test; trailing spaces have no effect
    LOGICAL :: System_Isblk
    !! `.TRUE.` for a block device; `.FALSE.` if it does not exist
  END FUNCTION System_Isblk
END INTERFACE

!----------------------------------------------------------------------------
!                                                System_Isdir@EnquiryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-06
! summary: Checks if a pathname is a directory
!
! Checks if `dirname` names a directory.
! Trailing spaces in `dirname` are ignored.
!
! Returns:
!   `.TRUE.` if the path is a directory. Otherwise `.FALSE.`.
!
! Examples
!
! - [test 1](|base|System/examples/System_Isdir_test_1.F90)
!
! See also: [[System_Isreg]], [[System_Islnk]]

INTERFACE
  MODULE ELEMENTAL IMPURE FUNCTION System_Isdir(dirname)
    CHARACTER(len=*), INTENT(in) :: dirname
    !! path to test; trailing spaces have no effect
    LOGICAL :: System_Isdir
    !! `.TRUE.` for a directory; `.FALSE.` if it does not exist
  END FUNCTION System_Isdir
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE SystemEnquiry_Method
