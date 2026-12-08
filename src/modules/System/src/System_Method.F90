! This module is mainly taken from the source:
! https://github.com/urbanjost/M_system.
! The Author's name is John S. Urban
!
! The original name of the program has been changed
! from M_SYSTEM to System_Method.
!
! The routine is divided into Modules and Submodules.
!
! This is to confirm to the coding sytles of easifem.
! Original program has been re-organized into module and submodule.
! If you are using easifem for getting methods defined in this
! module, then please use M_System module by using the above link.
! We would like to thank the original author Urban Jost for creating
! This useful module.

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-07
! summary: Fortran interface to the C system calls
!
! This module gives access to the C system calls from Fortran.
! It holds no code of its own.
! It re-exports these modules.
!
! - `SystemOptions`: constants and types shared by the interfaces.
! - `SystemInterface`: interfaces to the C routines.
! - `SystemSignal_Method`: handlers for system signals.
! - `SystemFile_Method`: files and directories.
! - `SystemEnvironment_Method`: environment variables.
! - `SystemEnquiry_Method`: tests of the existence, access and type
!   of a pathname.
! - `SystemProcess_Method`: process, machine and user information.
!
! A system call hands control to the operating system.
! It is slower than a normal function call.
! The program may wait until the system call ends.
!
! @note
! Always check the return value of a system call.
! @endnote

MODULE System_Method
USE SystemOptions
USE SystemInterface
USE SystemSignal_Method
USE SystemFile_Method
USE SystemEnvironment_Method
USE SystemEnquiry_Method
USE SystemProcess_Method
END MODULE System_Method
