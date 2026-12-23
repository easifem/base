!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: SetPrecondition computes the factors of all ILU kinds
!
! Description:
!   The matrix comes from a five-point grid and is not symmetric. Each of
!   the seven kinds must be ready, with arrays of the correct size. The
!   matrix must not change. ILUT, ILUTP, ILUD, ILUDP and ILUK must give the
!   same factors as the getILU routines. ILU0 and MILU0 must give the same
!   factors for sorted and for unsorted columns.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: CSRPrecondition_
USE BaseType, ONLY: TypePrecondOpt
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: getILUD
USE CSRMatrix_Method, ONLY: getILUDP
USE CSRMatrix_Method, ONLY: getILUK
USE CSRMatrix_Method, ONLY: getILUT
USE CSRMatrix_Method, ONLY: getILUTP
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetPrecondition
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nx = 7, n = nx * nx, lfil = 3, mbloc = n
REAL(DFP), PARAMETER :: droptol = 0.01_DFP, permtol = 0.5_DFP, &
                        alpha = 0.5_DFP
CHARACTER(5), PARAMETER :: names(7) = &
  ["ilut ", "ilutp", "ilud ", "iludp", "iluk ", "ilu0 ", "milu0"]

INTEGER(I4B) :: kinds(7), kk, ierr
TYPE(CSRMatrix_) :: mat, matr
TYPE(CSRPrecondition_) :: precond, precondr
REAL(DFP), ALLOCATABLE :: A0(:), ALU(:)
INTEGER(I4B), ALLOCATABLE :: JA0(:), JLU(:), JU(:), IPERM(:), LEVS(:)
LOGICAL(LGT) :: isok

kinds = [TypePrecondOpt%ilut, TypePrecondOpt%ilutp, TypePrecondOpt%ilud, &
         TypePrecondOpt%iludp, TypePrecondOpt%iluk, TypePrecondOpt%ilu0, &
         TypePrecondOpt%milu0]

! a small diagonal, so that ILUTP and ILUDP swap columns
CALL GridMatrix(mat, nx, 0.5_DFP, 0.3_DFP, .FALSE.)
A0 = mat%A
JA0 = mat%csr%JA

! Test 1: all kinds
DO kk = 1, 7
  ierr = 100
  CALL SetPrecondition(obj=mat, precond=precond, name=kinds(kk), &
                       lfil=lfil, droptol=droptol, permtol=permtol, &
                       mbloc=mbloc, alpha=alpha, ierr=ierr)
  CALL OK(ierr .EQ. 0, names(kk)//": ierr is 0")

  isok = precond%isInitiated .AND. precond%pmatName .EQ. kinds(kk) .AND. &
         precond%nrow .EQ. n .AND. precond%ncol .EQ. n
  CALL OK(isok, names(kk)//": name and shape")

  isok = SIZE(precond%A) .EQ. precond%nnz .AND. &
         SIZE(precond%JA) .EQ. precond%nnz .AND. &
         precond%JA(n + 1) .EQ. precond%nnz + 1 .AND. &
         SIZE(precond%JU) .EQ. n
  CALL OK(isok, names(kk)//": size of the arrays")

  isok = ALL(mat%A .EQ. A0) .AND. ALL(mat%csr%JA .EQ. JA0)
  CALL OK(isok, names(kk)//": the matrix does not change")

  isok = ALLOCATED(precond%IPERM) .EQV. (kk .EQ. 2 .OR. kk .EQ. 4)
  CALL OK(isok, names(kk)//": IPERM only for ilutp and iludp")

  isok = ALLOCATED(precond%LEVS) .EQV. (kk .EQ. 5)
  CALL OK(isok, names(kk)//": LEVS only for iluk")

  SELECT CASE (kk)
  CASE (1)
    CALL getILUT(obj=mat, ALU=ALU, JLU=JLU, JU=JU, lfil=lfil, &
                 droptol=droptol)
  CASE (2)
    CALL getILUTP(obj=mat, ALU=ALU, JLU=JLU, JU=JU, lfil=lfil, &
                  droptol=droptol, permtol=permtol, mbloc=mbloc, &
                  IPERM=IPERM)
  CASE (3)
    CALL getILUD(obj=mat, ALU=ALU, JLU=JLU, JU=JU, alpha=alpha, &
                 droptol=droptol)
  CASE (4)
    CALL getILUDP(obj=mat, ALU=ALU, JLU=JLU, JU=JU, alpha=alpha, &
                  droptol=droptol, permtol=permtol, mbloc=mbloc, &
                  IPERM=IPERM)
  CASE (5)
    CALL getILUK(obj=mat, ALU=ALU, JLU=JLU, JU=JU, lfil=lfil, LEVS=LEVS)
  CASE DEFAULT
    ! there is no getILU0 and no getMILU0
  END SELECT

  IF (kk .LE. 5) THEN
    CALL OK(IsSame(precond), names(kk)//": same factors as getILU")
  END IF

  IF (kk .EQ. 2 .OR. kk .EQ. 4) THEN
    CALL OK(ALL(precond%IPERM .EQ. IPERM), &
            names(kk)//": same permutation as getILU")
    CALL OK(COUNT(IPERM(1:n) .NE. IPERM(n + 1:2 * n)) .GT. 0, &
            names(kk)//": the test swaps columns")
  END IF
END DO

! Test 2: ILU0 and MILU0 with unsorted columns
CALL GridMatrix(matr, nx, 0.5_DFP, 0.3_DFP, .TRUE.)
JA0 = matr%csr%JA
CALL OK(ANY(JA0 .NE. mat%csr%JA), "the columns are not sorted")

DO kk = 6, 7
  CALL SetPrecondition(obj=mat, precond=precond, name=kinds(kk))
  CALL SetPrecondition(obj=matr, precond=precondr, name=kinds(kk))
  isok = SIZE(precond%A) .EQ. SIZE(precondr%A)
  IF (isok) isok = ALL(precond%A(1:n) .EQ. precondr%A(1:n)) .AND. &
                   ALL(precond%A(n + 2:) .EQ. precondr%A(n + 2:)) .AND. &
                   ALL(precond%JA .EQ. precondr%JA)
  CALL OK(isok, names(kk)//": same factors for unsorted columns")
  CALL OK(ALL(matr%csr%JA .EQ. JA0), &
          names(kk)//": the unsorted matrix does not change")
END DO

CALL DEALLOCATE(precond)
CALL DEALLOCATE(precondr)
CALL DEALLOCATE(mat)
CALL DEALLOCATE(matr)

CONTAINS

! compare with ALU, JLU and JU, which can be longer. Entry n + 1 of the
! values is not used
FUNCTION IsSame(obj) RESULT(ans)
  TYPE(CSRPrecondition_), INTENT(IN) :: obj
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: m

  m = JLU(n + 1) - 1
  ans = obj%nnz .EQ. m
  IF (.NOT. ans) RETURN
  ans = ALL(obj%A(1:n) .EQ. ALU(1:n)) .AND. &
        ALL(obj%A(n + 2:m) .EQ. ALU(n + 2:m)) .AND. &
        ALL(obj%JA .EQ. JLU(1:m)) .AND. ALL(obj%JU .EQ. JU)
END FUNCTION IsSame

! Five-point matrix on an nx by nx grid: diagonal d, west and south
! neighbours -1 - c, east and north neighbours -1 + c.
! With isReverse the columns of each row are in decreasing order.
SUBROUTINE GridMatrix(obj, nx, d, c, isReverse)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: nx
  REAL(DFP), INTENT(IN) :: d, c
  LOGICAL(LGT), INTENT(IN) :: isReverse

  INTEGER(I4B) :: ii, jj, irow, kk, mm, nnz, nrow, cols(5)
  REAL(DFP) :: vals(5)
  LOGICAL(LGT) :: isok(5)
  INTEGER(I4B), ALLOCATABLE :: IA(:), JA(:)
  REAL(DFP), ALLOCATABLE :: A(:)

  nrow = nx * nx
  ALLOCATE (IA(nrow + 1), JA(5 * nrow), A(5 * nrow))
  vals = [-1.0_DFP - c, -1.0_DFP - c, d, -1.0_DFP + c, -1.0_DFP + c]
  nnz = 0
  IA(1) = 1
  DO jj = 1, nx
    DO ii = 1, nx
      irow = (jj - 1) * nx + ii
      cols = [irow - nx, irow - 1, irow, irow + 1, irow + nx]
      isok = [jj .GT. 1, ii .GT. 1, .TRUE., ii .LT. nx, jj .LT. nx]
      colLoop: DO kk = 1, 5
        mm = MERGE(6 - kk, kk, isReverse)
        IF (.NOT. isok(mm)) CYCLE colLoop
        nnz = nnz + 1
        JA(nnz) = cols(mm)
        A(nnz) = vals(mm)
      END DO colLoop
      IA(irow + 1) = nnz + 1
    END DO
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))

  ! Initiate sorts the columns, so set the order again
  obj%A = A(1:nnz)
  obj%csr%JA = JA(1:nnz)
END SUBROUTINE GridMatrix

END PROGRAM main
