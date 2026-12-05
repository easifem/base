!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing System_Clearenv with an entry that cannot be removed
!
! The test puts its own one-entry table in place of the C `environ`.
! On macOS a Fortran `BIND(C)` variable named `environ` is a separate
! definition in the program, not the `environ` of the C library, so the
! test gets the address of the real one from `_NSGetEnviron`.
! If the swap does not take effect, the test does not call
! `System_Clearenv`, so the real environment is never cleared.

MODULE EnvironTable
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_F_POINTER
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_PTR
IMPLICIT NONE
PRIVATE
PUBLIC :: GetEnvironPointer

#ifdef __APPLE__
INTERFACE
  FUNCTION NSGetEnviron() RESULT(ans) BIND(C, name="_NSGetEnviron")
    IMPORT :: C_PTR
    TYPE(C_PTR) :: ans
    !! address of the C variable `environ`
  END FUNCTION NSGetEnviron
END INTERFACE
#else
TYPE(C_PTR), TARGET, BIND(C, name="environ") :: environ
!! the C table of environment entries
#endif

CONTAINS

!> Returns a Fortran pointer to the C variable `environ`
FUNCTION GetEnvironPointer() RESULT(ans)
  TYPE(C_PTR), POINTER :: ans
  !! pointer to the C variable `environ`
#ifdef __APPLE__
  CALL C_F_POINTER(NSGetEnviron(), ans)
#else
  ans => environ
#endif
END FUNCTION GetEnvironPointer

END MODULE EnvironTable

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_LOC
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_PTR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_PTR
USE EnvironTable, ONLY: GetEnvironPointer
USE SystemEnvironment_Method, ONLY: System_Clearenv
USE SystemEnvironment_Method, ONLY: System_Readenv
USE SystemInterface, ONLY: System_Initenv
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: noEquals = "EASIFEM_NO_EQUALS"
CHARACTER(kind=C_CHAR), TARGET :: entry(LEN(noEquals) + 1)
TYPE(C_PTR), TARGET :: table(2)
TYPE(C_PTR), POINTER :: envp
TYPE(C_PTR) :: saved
CHARACTER(:), ALLOCATABLE :: string
INTEGER :: ierr
INTEGER :: i
LOGICAL :: swapped

! An environment with one entry without "=", as execve can give
DO i = 1, LEN(noEquals)
  entry(i) = noEquals(i:i)
END DO
entry(LEN(noEquals) + 1) = C_NULL_CHAR
table(1) = C_LOC(entry)
table(2) = C_NULL_PTR

envp => GetEnvironPointer()
saved = envp
envp = C_LOC(table)

! Check that the library now sees the one-entry table
CALL System_Initenv()
string = System_Readenv()
swapped = string .EQ. noEquals

IF (swapped) THEN
  ! Test 1: the entry cannot be removed, so ierr is not 0 (no endless loop)
  CALL System_Clearenv(ierr)
  CALL OK(ierr .NE. 0, "System_Clearenv: ierr for an entry without =")

  ! Test 2: the entry stays in the environment
  CALL System_Initenv()
  string = System_Readenv()
  CALL OK(string .EQ. noEquals, "System_Clearenv: entry stays")
ELSE
  CALL OK(.TRUE., "System_Clearenv: skipped, environ could not be swapped")
END IF

envp = saved
CALL System_Initenv()
END PROGRAM main
