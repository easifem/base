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
! summary: Constants and types shared by the system call interfaces
!
! This module holds the constants and types that the `System` modules
! need to call C system functions.
!
! 1. File permission bits, such as `R_USR` and `RWX_G`, for functions that
!    take a file mode.
! 2. Access checks, such as `F_OK` and `R_OK`.
! 3. Directory entry types for reading directories.
!
! The permission bits get their values from the C side at link time.

MODULE SystemOptions
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LONG
USE ISO_C_BINDING, ONLY: C_SHORT
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT32
IMPLICIT NONE

PRIVATE

INTEGER(I4B), PARAMETER, PUBLIC :: System_mode_t = INT32
!! Kind of a file mode, the Fortran counterpart of the C type `mode_t`.
!! POSIX systems use `mode_t` to store file permissions.

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTEGER(System_mode_t), PUBLIC, BIND(c, name="FS_IRGRP") :: R_GRP
!! permission bit: group can read
INTEGER(System_mode_t), PUBLIC, BIND(c, name="FS_IROTH") :: R_OTH
!! permission bit: others can read
INTEGER(System_mode_t), PUBLIC, BIND(c, name="FS_IRUSR") :: R_USR
!! permission bit: owner can read
INTEGER(System_mode_t), PUBLIC, BIND(c, name="FS_IRWXG") :: RWX_G
!! permission bits: group can read, write and execute
INTEGER(System_mode_t), PUBLIC, BIND(c, name="FS_IRWXO") :: RWX_O
!! permission bits: others can read, write and execute
INTEGER(System_mode_t), PUBLIC, BIND(c, name="FS_IRWXU") :: RWX_U
!! permission bits: owner can read, write and execute
INTEGER(System_mode_t), PUBLIC, BIND(c, name="FS_IWGRP") :: W_GRP
!! permission bit: group can write
INTEGER(System_mode_t), PUBLIC, BIND(c, name="FS_IWOTH") :: W_OTH
!! permission bit: others can write
INTEGER(System_mode_t), PUBLIC, BIND(c, name="FS_IWUSR") :: W_USR
!! permission bit: owner can write
INTEGER(System_mode_t), PUBLIC, BIND(c, name="FS_IXGRP") :: X_GRP
!! permission bit: group can execute
INTEGER(System_mode_t), PUBLIC, BIND(c, name="FS_IXOTH") :: X_OTH
!! permission bit: others can execute
INTEGER(System_mode_t), PUBLIC, BIND(c, name="FS_IXUSR") :: X_USR
!! permission bit: owner can execute
INTEGER(System_mode_t), PUBLIC, BIND(c, name="FDEFFILEMODE") :: DEFFILEMODE
!! default mode for a new file, the C constant `DEFFILEMODE`
INTEGER(System_mode_t), PUBLIC, BIND(c, name="FACCESSPERMS") :: ACCESSPERMS
!! all permission bits of owner, group and others, the C constant
!! `ACCESSPERMS`

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTEGER(C_INT), PUBLIC, PARAMETER :: F_OK = 0
!! access check: the file exists
INTEGER(C_INT), PUBLIC, PARAMETER :: R_OK = 4
!! access check: the file can be read
INTEGER(C_INT), PUBLIC, PARAMETER :: W_OK = 2
!! access check: the file can be written
INTEGER(C_INT), PUBLIC, PARAMETER :: X_OK = 1
!! access check: the file can be executed

INTEGER(I4B), PARAMETER :: MAX_STR_LEN = 256
!! maximum length of a file name in a directory entry

!----------------------------------------------------------------------------
!                                                              dirent_SYSTEMA
!----------------------------------------------------------------------------

!> author: John S. Urban
! date: 2026-02-04
! summary: Directory entry with the layout of the C `struct dirent`
!
! This type matches the C `struct dirent` of Linux systems.
! It holds one entry read from a directory.

TYPE, BIND(C) :: dirent_SYSTEMA
  INTEGER(C_LONG) :: d_ino
  !! inode number of the entry
  INTEGER(C_LONG) :: d_off
  !! offset to the next entry
  INTEGER(C_SHORT) :: d_reclen
  !! length of this record
  CHARACTER(len=1, kind=C_CHAR) :: d_name(MAX_STR_LEN)
  !! name of the entry, ended by a null character
END TYPE dirent_SYSTEMA

!----------------------------------------------------------------------------
!                                                              dirent_CYGWIN
!----------------------------------------------------------------------------

!> author: John S. Urban
! date: 2026-02-04
! summary: Directory entry with the layout of `struct dirent` on Cygwin
!
! This type matches the C `struct dirent` of Cygwin.
! It holds one entry read from a directory.

TYPE, BIND(C) :: dirent_CYGWIN
  INTEGER(C_INT) :: d_version
  !! version of the structure
  INTEGER(C_LONG) :: d_ino
  !! inode number of the entry
  CHARACTER(kind=C_CHAR) :: d_type
  !! type of the entry
  CHARACTER(kind=C_CHAR) :: d_unused1(3)
  !! padding, not used
  INTEGER(C_INT) :: d_internal1
  !! reserved for internal use
  CHARACTER(len=1, kind=C_CHAR) :: d_name(MAX_STR_LEN)
  !! name of the entry, ended by a null character
END TYPE dirent_CYGWIN

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE SystemOptions
