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
! date: 2026-12-23
! summary: Preconditioners of a CSR matrix

SUBMODULE(CSRMatrix_PreconditionMethods) Methods
USE BaseType, ONLY: TypePrecondOpt
USE CSRMatrix_ConstructorMethods, ONLY: GetNNZ
USE CSRMatrix_ConstructorMethods, ONLY: Shape
USE CSRMatrix_LUSolveMethods, ONLY: LUSOLVE
USE CSRMatrix_LUSolveMethods, ONLY: LUTSOLVE
USE Display_Method, ONLY: ToString
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: stderr
USE InputUtility, ONLY: Input
USE ReallocateUtility, ONLY: Reallocate
USE Sparsekit_FormatsMethods, ONLY: CSRIsSorted
USE Sparsekit_ILUMethods, ONLY: ILU0
USE Sparsekit_ILUMethods, ONLY: ILUD
USE Sparsekit_ILUMethods, ONLY: ILUDP
USE Sparsekit_ILUMethods, ONLY: ILUK
USE Sparsekit_ILUMethods, ONLY: ILUT
USE Sparsekit_ILUMethods, ONLY: ILUTP
USE Sparsekit_ILUMethods, ONLY: MILU0
USE Sparsekit_UnaryMethods, ONLY: CSRSort
IMPLICIT NONE

! LinSolverOpt_ and MatrixField_ of easifemClasses use the same defaults
INTEGER(I4B), PARAMETER :: default_lfil = 5
INTEGER(I4B), PARAMETER :: default_mbloc = 10
REAL(DFP), PARAMETER :: default_droptol = 0.005_DFP
REAL(DFP), PARAMETER :: default_permtol = 0.1_DFP
REAL(DFP), PARAMETER :: default_alpha = 1.0_DFP
REAL(DFP), PARAMETER :: default_omega = 1.0_DFP

! Values of ierr
INTEGER(I4B), PARAMETER :: err_column = -1
INTEGER(I4B), PARAMETER :: err_large = -2
INTEGER(I4B), PARAMETER :: err_option = -4
INTEGER(I4B), PARAMETER :: err_zero_row = -5
INTEGER(I4B), PARAMETER :: err_shape = -6
INTEGER(I4B), PARAMETER :: err_name = -7

CONTAINS

!----------------------------------------------------------------------------
!                                                            SetPrecondition
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetPrecondition
INTEGER(I4B) :: s(2), info

s = Shape(obj)

CALL precond_Deallocate(precond)
precond%pmatName = name
precond%nrow = s(1)
precond%ncol = s(2)
precond%lfil = Input(default=default_lfil, option=lfil)
precond%mbloc = Input(default=default_mbloc, option=mbloc)
precond%droptol = Input(default=default_droptol, option=droptol)
precond%permtol = Input(default=default_permtol, option=permtol)
precond%alpha = Input(default=default_alpha, option=alpha)
precond%omega = Input(default=default_omega, option=omega)

IF (s(1) .NE. s(2)) THEN
  info = err_shape

ELSE
  SELECT CASE (name)
  CASE (TypePrecondOpt%ilu0, TypePrecondOpt%milu0)
    CALL SetNoFill(obj=obj, precond=precond, info=info)

  CASE (TypePrecondOpt%ilut, TypePrecondOpt%ilutp, TypePrecondOpt%ilud, &
        TypePrecondOpt%iludp, TypePrecondOpt%iluk)
    CALL SetWithFill(obj=obj, precond=precond, info=info)

  CASE (TypePrecondOpt%jacobi, TypePrecondOpt%ssor)
    CALL SetFromSplitting(obj=obj, precond=precond, info=info, &
                          isPositive=Input(default=.FALSE., &
                                           option=isPositive))

  CASE DEFAULT
    info = err_name
  END SELECT
END IF

IF (info .EQ. 0) THEN
  CALL TrimFactors(precond)
  precond%isInitiated = .TRUE.
ELSE
  CALL precond_Deallocate(precond)
END IF

IF (PRESENT(ierr)) THEN
  ierr = info
  RETURN
END IF

IF (info .NE. 0) THEN
  CALL ErrorMsg(msg=GetErrorText(info), file=__FILE__, &
                routine="obj_SetPrecondition()", line=__LINE__, &
                unitno=stderr)
  STOP 1
END IF
END PROCEDURE obj_SetPrecondition

!----------------------------------------------------------------------------
!                                                                  SetNoFill
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Compute the ILU0 or MILU0 factors
!
! The factors have the pattern of the matrix, so their size is known.

SUBROUTINE SetNoFill(obj, precond, info)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  !! square matrix
  TYPE(CSRPrecondition_), INTENT(INOUT) :: precond
  !! `pmatName` and `nrow` are set. The factors are made here.
  INTEGER(I4B), INTENT(OUT) :: info
  !! 0 on success, else the row with the zero pivot

  INTEGER(I4B) :: n, nnz
  LOGICAL(LGT) :: isSorted
  INTEGER(I4B), ALLOCATABLE :: iw(:), ja(:)
  REAL(DFP), ALLOCATABLE :: a(:)

  n = precond%nrow
  nnz = GetNNZ(obj)
  info = 0
  isSorted = .TRUE.

  ALLOCATE (iw(n))
  CALL Reallocate(precond%A, nnz + n + 1, precond%JA, nnz + n + 1)
  CALL Reallocate(precond%JU, n)

  CALL CSRIsSorted(n, obj%csr%IA, obj%csr%JA, isSorted)

  IF (isSorted) THEN
    CALL Factor(obj%A, obj%csr%JA)
  ELSE
    a = obj%A
    ja = obj%csr%JA
    CALL CSRSort(n, a, ja, obj%csr%IA, .TRUE.)
    CALL Factor(a, ja)
  END IF

CONTAINS

  SUBROUTINE Factor(aa, jja)
    REAL(DFP), INTENT(IN) :: aa(:)
    INTEGER(I4B), INTENT(IN) :: jja(:)

    IF (precond%pmatName .EQ. TypePrecondOpt%ilu0) THEN
      CALL ILU0(n, aa, jja, obj%csr%IA, precond%A, precond%JA, &
                precond%JU, iw, info)
    ELSE
      CALL MILU0(n, aa, jja, obj%csr%IA, precond%A, precond%JA, &
                 precond%JU, iw, info)
    END IF
  END SUBROUTINE Factor
END SUBROUTINE SetNoFill

!----------------------------------------------------------------------------
!                                                                SetWithFill
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Compute the ILUT, ILUTP, ILUD, ILUDP or ILUK factors
!
! The size of the factors is not known before. The routine starts with the
! size of the matrix. If the factors do not fit, it tries a larger size.

SUBROUTINE SetWithFill(obj, precond, info)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  !! square matrix
  TYPE(CSRPrecondition_), INTENT(INOUT) :: precond
  !! the options are set. The factors are made here.
  INTEGER(I4B), INTENT(OUT) :: info
  !! 0 on success

  INTEGER(I4B) :: n, iwk
  LOGICAL(LGT) :: isok, isPivot, isLevel, isDrop
  INTEGER(I4B), ALLOCATABLE :: jw(:), ja(:)
  REAL(DFP), ALLOCATABLE :: w(:)

  n = precond%nrow
  isPivot = precond%pmatName .EQ. TypePrecondOpt%ilutp .OR. &
            precond%pmatName .EQ. TypePrecondOpt%iludp
  isLevel = precond%pmatName .EQ. TypePrecondOpt%iluk
  isDrop = precond%pmatName .EQ. TypePrecondOpt%ilud .OR. &
           precond%pmatName .EQ. TypePrecondOpt%iludp

  ! ILUTP and ILUDP divide by mbloc
  info = err_option
  IF (isPivot .AND. precond%mbloc .LT. 1) RETURN
  IF (.NOT. isDrop .AND. precond%lfil .LT. 0) RETURN

  ! the largest work arrays that one of the five routines needs
  ALLOCATE (jw(3 * n), w(2 * n + 1))
  CALL Reallocate(precond%JU, n)
  IF (isPivot) CALL Reallocate(precond%IPERM, 2 * n)

  ! MSR needs n + 1 entries plus the off-diagonal entries
  iwk = GetNNZ(obj) + n + 1

  tryLoop: DO
    CALL Reallocate(precond%A, iwk, precond%JA, iwk)
    IF (isLevel) CALL Reallocate(precond%LEVS, iwk)

    ! ILUTP and ILUDP change the column numbers, so they get a copy
    IF (isPivot) ja = obj%csr%JA

    info = 0

    SELECT CASE (precond%pmatName)
    CASE (TypePrecondOpt%ilut)
      CALL ILUT(n, obj%A, obj%csr%JA, obj%csr%IA, precond%lfil, &
                precond%droptol, precond%A, precond%JA, precond%JU, iwk, &
                w, jw, info)

    CASE (TypePrecondOpt%ilutp)
      CALL ILUTP(n, obj%A, ja, obj%csr%IA, precond%lfil, precond%droptol, &
                 precond%permtol, precond%mbloc, precond%A, precond%JA, &
                 precond%JU, iwk, w, jw, precond%IPERM, info)

    CASE (TypePrecondOpt%ilud)
      CALL ILUD(n, obj%A, obj%csr%JA, obj%csr%IA, precond%alpha, &
                precond%droptol, precond%A, precond%JA, precond%JU, iwk, &
                w, jw, info)

    CASE (TypePrecondOpt%iludp)
      CALL ILUDP(n, obj%A, ja, obj%csr%IA, precond%alpha, &
                 precond%droptol, precond%permtol, precond%mbloc, &
                 precond%A, precond%JA, precond%JU, iwk, w, jw, &
                 precond%IPERM, info)

    CASE DEFAULT
      CALL ILUK(n, obj%A, obj%csr%JA, obj%csr%IA, precond%lfil, precond%A, &
                precond%JA, precond%JU, precond%LEVS, iwk, w, jw, info)
    END SELECT

    ! -3 is a zero row in ILUD and ILUDP, and an overflow in the others
    IF (info .EQ. -3) info = MERGE(err_zero_row, err_large, isDrop)

    IF (info .NE. err_large) EXIT tryLoop

    ! the next size must fit in I4B
    isok = iwk .LE. HUGE(iwk) / 2 - n
    IF (.NOT. isok) EXIT tryLoop
    iwk = MAX(iwk + n, 2 * iwk)
  END DO tryLoop
END SUBROUTINE SetWithFill

!----------------------------------------------------------------------------
!                                                           SetFromSplitting
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Compute the Jacobi or SSOR factors
!
! The matrix is `A = D + E + F`. Here `D` is the diagonal, `E` is the lower
! part and `F` is the upper part.
!
! - Jacobi: `L = I` and `U = D`.
! - SSOR: `L = I + omega E D^{-1}` and `U = scale (D + omega F)`. Here
!   `scale` is `1 / (omega (2 - omega))`.
!
! If `isPositive` is true, `D` is positive, see [[SetPrecondition]].
!
! The columns of the matrix can be in any order.

SUBROUTINE SetFromSplitting(obj, precond, info, isPositive)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  !! square matrix
  TYPE(CSRPrecondition_), INTENT(INOUT) :: precond
  !! `pmatName`, `nrow` and `omega` are set. The factors are made here.
  INTEGER(I4B), INTENT(OUT) :: info
  !! 0 on success, else the row without diagonal or a negative error code
  LOGICAL(LGT), INTENT(IN) :: isPositive
  !! if true, use a positive diagonal

  INTEGER(I4B) :: n, ii, jj, icol, pos, nnz
  REAL(DFP) :: omega, scale
  LOGICAL(LGT) :: isok, isSSOR
  REAL(DFP), ALLOCATABLE :: diag(:)

  n = precond%nrow
  omega = precond%omega
  isSSOR = precond%pmatName .EQ. TypePrecondOpt%ssor

  info = err_option
  isok = omega .GT. 0.0_DFP .AND. omega .LT. 2.0_DFP
  IF (isSSOR .AND. .NOT. isok) RETURN

  info = err_column
  nnz = obj%csr%IA(n + 1) - 1
  isok = ALL(obj%csr%JA(1:nnz) .GE. 1 .AND. obj%csr%JA(1:nnz) .LE. n)
  IF (.NOT. isok) RETURN

  ! L needs the diagonal of the other rows, so get all of them first
  ALLOCATE (diag(n))
  DO ii = 1, n
    diag(ii) = 0.0_DFP
    DO jj = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
      IF (obj%csr%JA(jj) .EQ. ii) diag(ii) = diag(ii) + obj%A(jj)
    END DO
  END DO
  IF (isPositive) CALL MakePositive()

  DO ii = 1, n
    info = ii
    IF (diag(ii) .EQ. 0.0_DFP) RETURN
  END DO
  info = 0

  ! MSR needs n + 1 entries plus the off-diagonal entries of SSOR. With
  ! isPositive, some rows can have no diagonal entry
  pos = n + 1
  IF (isSSOR) pos = nnz + n + 1
  CALL Reallocate(precond%A, pos, precond%JA, pos)
  CALL Reallocate(precond%JU, n)

  scale = 1.0_DFP
  IF (isSSOR) scale = 1.0_DFP / (omega * (2.0_DFP - omega))

  ! row ii of L starts at JA(ii), and row ii of U starts at JU(ii)
  pos = n + 2
  DO ii = 1, n
    precond%A(ii) = 1.0_DFP / (scale * diag(ii))
    precond%JA(ii) = pos

    IF (isSSOR) THEN
      lowerLoop: DO jj = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
        icol = obj%csr%JA(jj)
        IF (icol .GE. ii) CYCLE lowerLoop
        precond%A(pos) = omega * obj%A(jj) / diag(icol)
        precond%JA(pos) = icol
        pos = pos + 1
      END DO lowerLoop
    END IF

    precond%JU(ii) = pos

    IF (isSSOR) THEN
      upperLoop: DO jj = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
        icol = obj%csr%JA(jj)
        IF (icol .LE. ii) CYCLE upperLoop
        precond%A(pos) = scale * omega * obj%A(jj)
        precond%JA(pos) = icol
        pos = pos + 1
      END DO upperLoop
    END IF
  END DO

  precond%JA(n + 1) = pos
  ! this entry is not used in the MSR format
  precond%A(n + 1) = 0.0_DFP

CONTAINS

  ! absolute values, and the sum of A(i,j)^2 / |A(j,j)| for a zero diagonal
  SUBROUTINE MakePositive()
    REAL(DFP), ALLOCATABLE :: diag0(:)

    diag0 = ABS(diag)
    diag = diag0
    rowLoop: DO ii = 1, n
      IF (diag0(ii) .GT. 0.0_DFP) CYCLE rowLoop
      DO jj = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
        icol = obj%csr%JA(jj)
        IF (diag0(icol) .GT. 0.0_DFP) THEN
          diag(ii) = diag(ii) + obj%A(jj)**2 / diag0(icol)
        END IF
      END DO
    END DO rowLoop
  END SUBROUTINE MakePositive
END SUBROUTINE SetFromSplitting

!----------------------------------------------------------------------------
!                                                                TrimFactors
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Remove the unused end of the factors, and set `nnz`

PURE SUBROUTINE TrimFactors(precond)
  TYPE(CSRPrecondition_), INTENT(INOUT) :: precond
  !! preconditioner with complete factors

  INTEGER(I4B) :: nnz

  nnz = precond%JA(precond%nrow + 1) - 1
  precond%nnz = nnz
  precond%A = precond%A(1:nnz)
  precond%JA = precond%JA(1:nnz)
  IF (ALLOCATED(precond%LEVS)) precond%LEVS = precond%LEVS(1:nnz)
END SUBROUTINE TrimFactors

!----------------------------------------------------------------------------
!                                                               GetErrorText
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Text of an error code of SetPrecondition

FUNCTION GetErrorText(info) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: info
  !! error code, not 0
  CHARACTER(:), ALLOCATABLE :: ans
  !! text for the user

  SELECT CASE (info)
  CASE (1:)
    ans = "zero pivot, or zero or missing diagonal entry in row "// &
          ToString(info)
  CASE (err_large)
    ans = "the factors are too large"
  CASE (err_option)
    ans = "lfil should not be negative, mbloc should be at least 1, "// &
          "and omega should be more than 0 and less than 2"
  CASE (err_zero_row)
    ans = "the matrix has a zero row or a zero pivot"
  CASE (err_shape)
    ans = "the matrix should be square"
  CASE (err_name)
    ans = "name should be ilut, ilutp, ilud, iludp, iluk, ilu0, milu0, "// &
          "jacobi or ssor"
  CASE DEFAULT
    ans = "the column numbers of the matrix are wrong"
  END SELECT
END FUNCTION GetErrorText

!----------------------------------------------------------------------------
!                                                          ApplyPrecondition
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ApplyPrecondition
INTEGER(I4B) :: ii, n
LOGICAL(LGT) :: isok, isTranspose0
REAL(DFP), ALLOCATABLE :: work(:)

n = precond%nrow
isok = precond%isInitiated .AND. SIZE(rhs) .EQ. n .AND. SIZE(sol) .GE. n

IF (.NOT. isok) THEN
  CALL ErrorMsg(msg="precond is not ready, or the size of sol or rhs is "// &
                "wrong. nrow = "//ToString(n)//", SIZE(sol) = "// &
                ToString(SIZE(sol))//", SIZE(rhs) = "// &
                ToString(SIZE(rhs)), &
                file=__FILE__, routine="obj_ApplyPrecondition()", &
                line=__LINE__, unitno=stderr)
  RETURN
END IF

isTranspose0 = Input(default=.FALSE., option=isTranspose)

! without column swaps
IF (.NOT. ALLOCATED(precond%IPERM)) THEN
  CALL LUSOLVE(sol=sol, rhs=rhs, alu=precond%A, jlu=precond%JA, &
               ju=precond%JU, isTranspose=isTranspose0)
  RETURN
END IF

! with column swaps, M = L U P^T
ALLOCATE (work(n))

IF (isTranspose0) THEN
  ! (L U)^T sol = P^T rhs
  DO ii = 1, n
    work(ii) = rhs(precond%IPERM(ii))
  END DO
  CALL LUTSOLVE(sol=sol, rhs=work, alu=precond%A, jlu=precond%JA, &
                ju=precond%JU)

ELSE
  ! L U work = rhs, and then sol = P work
  CALL LUSOLVE(sol=work, rhs=rhs, alu=precond%A, jlu=precond%JA, &
               ju=precond%JU)
  DO ii = 1, n
    sol(precond%IPERM(ii)) = work(ii)
  END DO
END IF

DEALLOCATE (work)
END PROCEDURE obj_ApplyPrecondition

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE precond_Deallocate
TYPE(CSRPrecondition_) :: empty

! allocatable components that are not allocated in empty are deallocated
precond = empty
END PROCEDURE precond_Deallocate

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
