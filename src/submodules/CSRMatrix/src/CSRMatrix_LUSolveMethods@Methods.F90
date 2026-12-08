! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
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
!

!> author: Vikas Sharma, Ph. D.
! date: 14 July 2021
! summary: This submodule contains methods fors solving LU x = y
!
! Changes:
!   - 2026-12-08: explicit interfaces for the SPARSKIT routines LUSOL
!     and LUTSOL; the sizes of sol and of the factors are checked
!     before the solve (easifem/base#980)

SUBMODULE(CSRMatrix_LUSolveMethods) Methods
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: stderr
IMPLICIT NONE

! The SPARSKIT routines declare alu, jlu and ju as assumed-size arrays,
! so the interfaces below must do the same.
INTERFACE
  ! allow(C071)
  SUBROUTINE LUSOL(n, y, x, alu, jlu, ju)
    IMPORT :: I4B, DFP
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: y(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: x(n)
    !! solution
    REAL(DFP), INTENT(IN) :: alu(*)
    !! values of the LU factors in MSR format
    INTEGER(I4B), INTENT(IN) :: jlu(*)
    !! index array of the MSR format
    INTEGER(I4B), INTENT(IN) :: ju(*)
    !! start of each row of U in alu
  END SUBROUTINE LUSOL

  ! allow(C071)
  SUBROUTINE LUTSOL(n, y, x, alu, jlu, ju)
    IMPORT :: I4B, DFP
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: y(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: x(n)
    !! solution
    REAL(DFP), INTENT(IN) :: alu(*)
    !! values of the LU factors in MSR format
    INTEGER(I4B), INTENT(IN) :: jlu(*)
    !! index array of the MSR format
    INTEGER(I4B), INTENT(IN) :: ju(*)
    !! start of each row of U in alu
  END SUBROUTINE LUTSOL
END INTERFACE

CONTAINS

!----------------------------------------------------------------------------
!                                                               IsLUSizeOK
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Check the sizes of sol and of the MSR factors
!
! For `n` unknowns, `sol` needs at least `n` entries, `ju` at least `n`
! and `jlu` at least `n + 1`. The entries of the factors end at
! `jlu(n + 1) - 1`, so `alu` and `jlu` need at least that many
! entries (easifem/base#980).

PURE FUNCTION IsLUSizeOK(n, nsol, nalu, jlu, ju) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: n
  !! number of unknowns, `SIZE(rhs)`
  INTEGER(I4B), INTENT(IN) :: nsol
  !! size of sol
  INTEGER(I4B), INTENT(IN) :: nalu
  !! size of alu
  INTEGER(I4B), INTENT(IN) :: jlu(:)
  !! index array of the MSR format
  INTEGER(I4B), INTENT(IN) :: ju(:)
  !! start of each row of U in alu
  LOGICAL(LGT) :: ans
  !! true if the sizes fit

  INTEGER(I4B) :: nend

  ans = n .EQ. 0
  IF (ans) RETURN

  ans = (nsol .GE. n) .AND. (SIZE(ju) .GE. n) .AND. &
        (SIZE(jlu) .GE. n + 1) .AND. (nalu .GE. n)
  IF (.NOT. ans) RETURN

  nend = jlu(n + 1) - 1
  ans = (nend .LE. SIZE(jlu)) .AND. (nend .LE. nalu)
END FUNCTION IsLUSizeOK

!----------------------------------------------------------------------------
!                                                             LUSizeError
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Write the error message for wrong sizes

SUBROUTINE LUSizeError(routine)
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine

  CALL ErrorMsg(msg="SIZE(sol) must be at least SIZE(rhs), and alu, "// &
                "jlu and ju must hold the factors of a matrix with "// &
                "SIZE(rhs) rows; nothing is solved", &
                file=__FILE__, routine=routine, line=__LINE__, &
                unitno=stderr)
END SUBROUTINE LUSizeError

!----------------------------------------------------------------------------
!                                                                 LUSOLVE
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_LUSOLVE
INTEGER(I4B) :: n
LOGICAL(LGT) :: isTranspose0

n = SIZE(rhs)
IF (.NOT. IsLUSizeOK(n=n, nsol=SIZE(sol), nalu=SIZE(alu), jlu=jlu, &
                     ju=ju)) THEN
  CALL LUSizeError(routine="csrMat_LUSOLVE()")
  RETURN
END IF

isTranspose0 = .FALSE.
IF (PRESENT(isTranspose)) isTranspose0 = isTranspose

IF (isTranspose0) THEN
  CALL LUTSOL(n, rhs, sol, alu, jlu, ju)
ELSE
  CALL LUSOL(n, rhs, sol, alu, jlu, ju)
END IF
END PROCEDURE csrMat_LUSOLVE

!----------------------------------------------------------------------------
!                                                                 LUTSOLVE
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_LUTSOLVE
INTEGER(I4B) :: n

n = SIZE(rhs)
IF (.NOT. IsLUSizeOK(n=n, nsol=SIZE(sol), nalu=SIZE(alu), jlu=jlu, &
                     ju=ju)) THEN
  CALL LUSizeError(routine="csrMat_LUTSOLVE()")
  RETURN
END IF

CALL LUTSOL(n, rhs, sol, alu, jlu, ju)
END PROCEDURE csrMat_LUTSOLVE

END SUBMODULE Methods
