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

SUBMODULE(GE_LinearSolveMethods) Methods
USE ErrorHandling, ONLY: Errormsg
USE F95_LAPACK, ONLY: GELS
USE F95_LAPACK, ONLY: GELSD
USE F95_LAPACK, ONLY: GELSS
USE F95_LAPACK, ONLY: GELSY
USE F95_LAPACK, ONLY: GESV
USE F95_LAPACK, ONLY: GETRF
USE F95_LAPACK, ONLY: GETRS
USE GlobalData, ONLY: stderr
USE StringUtility, ONLY: UpperCase
IMPLICIT NONE

CHARACTER(*), PARAMETER :: modName = "GE_LinearSolveMethods@Methods.F90"

CONTAINS

!----------------------------------------------------------------------------
!                                                                      Solve
!----------------------------------------------------------------------------

MODULE PROCEDURE ge_solve_1
REAL(DFP), ALLOCATABLE :: At(:, :), W(:)
INTEGER(I4B) :: nw

nw = MAX(SIZE(A, 1), SIZE(A, 2))
#ifdef DEBUG_VER
CALL CheckSize(A=A, nb=SIZE(B), nx=SIZE(X), isTranspose=isTranspose, &
               routine="ge_solve_1()")
#endif

ALLOCATE (At(SIZE(A, 1), SIZE(A, 2)), W(nw))
At = A
W = 0.0_DFP
W(1:SIZE(B)) = B

CALL GE_Solve(A=At, ldw=nw, nrhs=1, W=W, IPIV=IPIV, &
              SolverName=SolverName, isTranspose=isTranspose, RANK=RANK, &
              RCOND=RCOND, S=S, info=info)

X = W(1:SIZE(X))
DEALLOCATE (At, W)
END PROCEDURE ge_solve_1

!----------------------------------------------------------------------------
!                                                                      Solve
!----------------------------------------------------------------------------

MODULE PROCEDURE ge_solve_2
REAL(DFP), ALLOCATABLE :: At(:, :), W(:, :)
INTEGER(I4B) :: nw, nrhs

nw = MAX(SIZE(A, 1), SIZE(A, 2))
nrhs = SIZE(B, 2)
#ifdef DEBUG_VER
CALL CheckSize(A=A, nb=SIZE(B, 1), nx=SIZE(X, 1), &
               isTranspose=isTranspose, routine="ge_solve_2()")
IF (SIZE(X, 2) .NE. nrhs) THEN
  CALL Errormsg(msg="SIZE(X, 2) should be equal to SIZE(B, 2).", &
                file=modName, routine="ge_solve_2()", line=__LINE__, &
                unitno=stderr)
  STOP
END IF
#endif

ALLOCATE (At(SIZE(A, 1), SIZE(A, 2)), W(nw, nrhs))
At = A
W = 0.0_DFP
W(1:SIZE(B, 1), :) = B

CALL GE_Solve(A=At, ldw=nw, nrhs=nrhs, W=W, IPIV=IPIV, &
              SolverName=SolverName, isTranspose=isTranspose, RANK=RANK, &
              RCOND=RCOND, S=S, info=info)

X = W(1:SIZE(X, 1), :)
DEALLOCATE (At, W)
END PROCEDURE ge_solve_2

!----------------------------------------------------------------------------
!                                                                   LinSolve
!----------------------------------------------------------------------------

MODULE PROCEDURE ge_linsolve_1
REAL(DFP), ALLOCATABLE :: W(:)
INTEGER(I4B) :: nw

nw = MAX(SIZE(A, 1), SIZE(A, 2))
#ifdef DEBUG_VER
CALL CheckSize(A=A, nb=SIZE(B), nx=SIZE(X), isTranspose=isTranspose, &
               routine="ge_linsolve_1()")
#endif

ALLOCATE (W(nw))
W = 0.0_DFP
W(1:SIZE(B)) = B

CALL GE_Solve(A=A, ldw=nw, nrhs=1, W=W, IPIV=IPIV, &
              SolverName=SolverName, isTranspose=isTranspose, RANK=RANK, &
              RCOND=RCOND, S=S, info=info)

X = W(1:SIZE(X))
DEALLOCATE (W)
END PROCEDURE ge_linsolve_1

!----------------------------------------------------------------------------
!                                                                   LinSolve
!----------------------------------------------------------------------------

MODULE PROCEDURE ge_linsolve_2
REAL(DFP), ALLOCATABLE :: W(:, :)
INTEGER(I4B) :: nw, nrhs

nw = MAX(SIZE(A, 1), SIZE(A, 2))
nrhs = SIZE(B, 2)
#ifdef DEBUG_VER
CALL CheckSize(A=A, nb=SIZE(B, 1), nx=SIZE(X, 1), &
               isTranspose=isTranspose, routine="ge_linsolve_2()")
IF (SIZE(X, 2) .NE. nrhs) THEN
  CALL Errormsg(msg="SIZE(X, 2) should be equal to SIZE(B, 2).", &
                file=modName, routine="ge_linsolve_2()", line=__LINE__, &
                unitno=stderr)
  STOP
END IF
#endif

ALLOCATE (W(nw, nrhs))
W = 0.0_DFP
W(1:SIZE(B, 1), :) = B

CALL GE_Solve(A=A, ldw=nw, nrhs=nrhs, W=W, IPIV=IPIV, &
              SolverName=SolverName, isTranspose=isTranspose, RANK=RANK, &
              RCOND=RCOND, S=S, info=info)

X = W(1:SIZE(X, 1), :)
DEALLOCATE (W)
END PROCEDURE ge_linsolve_2

!----------------------------------------------------------------------------
!                                                                   LinSolve
!----------------------------------------------------------------------------

MODULE PROCEDURE ge_linsolve_3
INTEGER(I4B) :: nw

nw = MAX(SIZE(A, 1), SIZE(A, 2))
#ifdef DEBUG_VER
IF (SIZE(B) .LT. nw) THEN
  CALL Errormsg(msg="SIZE(B) should be at least MAX(SIZE(A,1), SIZE(A,2)).", &
                file=modName, routine="ge_linsolve_3()", line=__LINE__, &
                unitno=stderr)
  STOP
END IF
#endif

CALL GE_Solve(A=A, ldw=nw, nrhs=1, W=B, IPIV=IPIV, &
              SolverName=SolverName, isTranspose=isTranspose, RANK=RANK, &
              RCOND=RCOND, S=S, info=info)
END PROCEDURE ge_linsolve_3

!----------------------------------------------------------------------------
!                                                                   LinSolve
!----------------------------------------------------------------------------

MODULE PROCEDURE ge_linsolve_4
INTEGER(I4B) :: nw

nw = MAX(SIZE(A, 1), SIZE(A, 2))
#ifdef DEBUG_VER
IF (SIZE(B, 1) .LT. nw) THEN
  CALL Errormsg( &
    msg="SIZE(B, 1) should be at least MAX(SIZE(A,1), SIZE(A,2)).", &
    file=modName, routine="ge_linsolve_4()", line=__LINE__, unitno=stderr)
  STOP
END IF
#endif

IF (SIZE(B, 1) .EQ. nw) THEN
  CALL GE_Solve(A=A, ldw=nw, nrhs=SIZE(B, 2), W=B, IPIV=IPIV, &
                SolverName=SolverName, isTranspose=isTranspose, &
                RANK=RANK, RCOND=RCOND, S=S, info=info)
ELSE
  CALL GE_Solve(A=A, ldw=nw, nrhs=SIZE(B, 2), W=B(1:nw, :), IPIV=IPIV, &
                SolverName=SolverName, isTranspose=isTranspose, &
                RANK=RANK, RCOND=RCOND, S=S, info=info)
END IF
END PROCEDURE ge_linsolve_4

!----------------------------------------------------------------------------
!                                                                   GE_Solve
!----------------------------------------------------------------------------

! Solve A X = B (or A^T X = B) with the solver given by SolverName.
!
! W holds B in its first rows on entry and X in its first rows on exit.
! It has ldw = MAX(M, N) rows, as LAPACK95 needs for GELS, GELSD, GELSS
! and GELSY. An unknown SolverName, or GESV with a rectangular A, sets
! info = -1000. If info is absent, the program stops.

SUBROUTINE GE_Solve(A, ldw, nrhs, W, IPIV, SolverName, isTranspose, RANK, &
                    RCOND, S, info)
  REAL(DFP), INTENT(INOUT) :: A(:, :)
  !! matrix of size M by N, destroyed on return
  INTEGER(I4B), INTENT(IN) :: ldw
  !! number of rows of W, MAX(M, N)
  INTEGER(I4B), INTENT(IN) :: nrhs
  !! number of right hand sides
  REAL(DFP), INTENT(INOUT) :: W(ldw, nrhs)
  !! right hand sides on entry, solutions on exit
  INTEGER(I4B), OPTIONAL, INTENT(OUT) :: IPIV(:)
  !! pivots of the LU factorization (GESV only)
  CHARACTER(*), OPTIONAL, INTENT(IN) :: SolverName
  !! name of the LAPACK solver
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
  !! true to solve with the transpose of A
  INTEGER(I4B), OPTIONAL, INTENT(OUT) :: RANK
  !! effective rank of A (GELSD, GELSS, GELSY)
  REAL(DFP), OPTIONAL, INTENT(IN) :: RCOND
  !! limit for the effective rank (GELSD, GELSS, GELSY)
  REAL(DFP), OPTIONAL, INTENT(OUT) :: S(:)
  !! singular values of A (GELSD, GELSS)
  INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
  !! LAPACK error flag

  ! internal variables
  CHARACTER(*), PARAMETER :: myName = "GE_Solve()"
  CHARACTER(:), ALLOCATABLE :: solver
  CHARACTER(1) :: trans
  LOGICAL(LGT) :: isSquare
  INTEGER(I4B), ALLOCATABLE :: lpiv(:)
  REAL(DFP), ALLOCATABLE :: At(:, :)

  isSquare = SIZE(A, 1) .EQ. SIZE(A, 2)

  trans = "N"
  IF (PRESENT(isTranspose)) THEN
    IF (isTranspose) trans = "T"
  END IF

  IF (PRESENT(SolverName)) THEN
    solver = UpperCase(TRIM(ADJUSTL(SolverName)))
  ELSE IF (isSquare) THEN
    solver = "GESV"
  ELSE
    solver = "GELS"
  END IF

  SELECT CASE (solver)
  CASE ("GESV")
    IF (.NOT. isSquare) THEN
      CALL ReportError(msg="GESV needs a square matrix.")
      RETURN
    END IF

    IF (trans .EQ. "N") THEN
      CALL GESV(A=A, B=W, IPIV=IPIV, info=info)
      RETURN
    END IF

    ALLOCATE (lpiv(SIZE(A, 1)))
    CALL GETRF(A=A, IPIV=lpiv, info=info)
    IF (PRESENT(IPIV)) IPIV = lpiv
    IF (PRESENT(info)) THEN
      IF (info .NE. 0) RETURN
    END IF
    CALL GETRS(A=A, IPIV=lpiv, B=W, TRANS=trans, info=info)

  CASE ("GELS")
    CALL GELS(A=A, B=W, TRANS=trans, info=info)

  CASE ("GELSD", "GELSS", "GELSY")
    IF (trans .EQ. "T") THEN
      At = TRANSPOSE(A)
      CALL LeastSquare(mat=At)
    ELSE
      CALL LeastSquare(mat=A)
    END IF

  CASE DEFAULT
    CALL ReportError(msg="Unknown SolverName = "//solver//".")
  END SELECT

CONTAINS

  SUBROUTINE LeastSquare(mat)
    REAL(DFP), INTENT(INOUT) :: mat(:, :)
    !! matrix of the least squares problem

    SELECT CASE (solver)
    CASE ("GELSD")
      CALL GELSD(A=mat, B=W, RANK=RANK, S=S, RCOND=RCOND, info=info)
    CASE ("GELSS")
      CALL GELSS(A=mat, B=W, RANK=RANK, S=S, RCOND=RCOND, info=info)
    CASE ("GELSY")
      CALL GELSY(A=mat, B=W, RANK=RANK, RCOND=RCOND, info=info)
    CASE DEFAULT
      ! GE_Solve calls LeastSquare only for the three names above
    END SELECT
  END SUBROUTINE LeastSquare

  SUBROUTINE ReportError(msg)
    CHARACTER(*), INTENT(IN) :: msg
    !! error message

    CALL Errormsg(msg=msg, file=modName, routine=myName, line=__LINE__, &
                  unitno=stderr)
    IF (.NOT. PRESENT(info)) STOP
    info = -1000
  END SUBROUTINE ReportError

END SUBROUTINE GE_Solve

!----------------------------------------------------------------------------
!                                                                  CheckSize
!----------------------------------------------------------------------------

! Check the number of rows of B and X against the shape of A.

#ifdef DEBUG_VER
SUBROUTINE CheckSize(A, nb, nx, isTranspose, routine)
  REAL(DFP), INTENT(IN) :: A(:, :)
  !! matrix
  INTEGER(I4B), INTENT(IN) :: nb
  !! number of rows of B
  INTEGER(I4B), INTENT(IN) :: nx
  !! number of rows of X
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
  !! true to solve with the transpose of A
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine

  INTEGER(I4B) :: mb, mx
  LOGICAL(LGT) :: isT

  isT = .FALSE.
  IF (PRESENT(isTranspose)) isT = isTranspose

  IF (isT) THEN
    mb = SIZE(A, 2)
    mx = SIZE(A, 1)
  ELSE
    mb = SIZE(A, 1)
    mx = SIZE(A, 2)
  END IF

  IF (nb .NE. mb .OR. nx .NE. mx) THEN
    CALL Errormsg(msg="B should have SIZE(A,1) rows and X SIZE(A,2) "// &
                  "rows (the other way round if isTranspose is true).", &
                  file=modName, routine=routine, line=__LINE__, &
                  unitno=stderr)
    STOP
  END IF
END SUBROUTINE CheckSize
#endif

END SUBMODULE Methods
