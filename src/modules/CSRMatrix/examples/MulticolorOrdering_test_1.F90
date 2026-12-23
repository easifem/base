!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: MulticolorOrdering gives diagonal blocks
!
! Description:
!   A five-point grid needs two colors, and a dense matrix needs one color
!   for each row. PERM must be a permutation, and IPERM its inverse. In the
!   permuted matrix, two different rows of the same color must have no
!   common entry. A matrix that is not square must give an empty ordering.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: SparseMatrixReOrdering_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MulticolorOrdering
USE CSRMatrix_Method, ONLY: Permute
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nx = 10, n = nx * nx, m = 6
TYPE(CSRMatrix_) :: mat
TYPE(SparseMatrixReOrdering_) :: reorder
INTEGER(I4B) :: ii, jj, ncolor
INTEGER(I4B), ALLOCATABLE :: colorPtr(:)

! Test 1: a grid with the natural numbering needs two colors
CALL GridMatrix(mat, [(ii, ii=1, n)])
CALL MulticolorOrdering(reorder=reorder, csrMat=mat, ncolor=ncolor, &
                        colorPtr=colorPtr)
CALL OK(TRIM(reorder%name) .EQ. "MULTICOLOR", "name")
CALL OK(ncolor .EQ. 2, "grid: two colors")
CALL OK(ALL(colorPtr .EQ. [1, n / 2 + 1, n + 1]), "grid: colorPtr")
CALL CheckOrdering(n, "grid")

! Test 2: a grid with a mixed numbering
CALL DEALLOCATE(mat)
CALL GridMatrix(mat, [(MOD(ii * 37, n) + 1, ii=1, n)])
CALL MulticolorOrdering(reorder=reorder, csrMat=mat, ncolor=ncolor, &
                        colorPtr=colorPtr)
CALL OK(ncolor .GE. 2 .AND. ncolor .LE. 5, "mixed grid: number of colors")
CALL CheckOrdering(n, "mixed grid")

! Test 3: a dense matrix, with the same reorder and colorPtr
CALL DEALLOCATE(mat)
CALL Initiate(obj=mat, A=[(1.0_DFP, ii=1, m * m)], &
              IA=[(1 + m * (ii - 1), ii=1, m + 1)], &
              JA=[((jj, jj=1, m), ii=1, m)])
CALL MulticolorOrdering(reorder=reorder, csrMat=mat, ncolor=ncolor, &
                        colorPtr=colorPtr)
CALL OK(ncolor .EQ. m, "dense: one color for each row")
CALL CheckOrdering(m, "dense")

! Test 4: a diagonal matrix, without the optional arguments
CALL DEALLOCATE(mat)
CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP, 3.0_DFP], IA=[1, 2, 3, 4], &
              JA=[1, 2, 3])
CALL MulticolorOrdering(reorder=reorder, csrMat=mat)
CALL OK(ALL(reorder%PERM .EQ. [1, 2, 3]), "diagonal: PERM")
CALL OK(ALL(reorder%IPERM .EQ. [1, 2, 3]), "diagonal: IPERM")

! Test 5: a matrix that is not square
CALL DEALLOCATE(mat)
CALL Initiate(obj=mat, ncol=3, nrow=2)
CALL MulticolorOrdering(reorder=reorder, csrMat=mat, ncolor=ncolor, &
                        colorPtr=colorPtr)
CALL OK(ncolor .EQ. 0 .AND. .NOT. ALLOCATED(reorder%PERM) .AND. &
        .NOT. ALLOCATED(colorPtr), "not square: empty ordering")
CALL DEALLOCATE(mat)

CONTAINS

! check the permutation, and that each color gives a diagonal block
SUBROUTINE CheckOrdering(nrow, msg)
  INTEGER(I4B), INTENT(IN) :: nrow
  CHARACTER(*), INTENT(IN) :: msg

  TYPE(CSRMatrix_) :: matp
  INTEGER(I4B) :: icolor, irow, k, jcol
  LOGICAL(LGT) :: isok

  CALL OK(SIZE(reorder%PERM) .EQ. nrow .AND. IsPermutation(reorder%PERM), &
          msg//": PERM is a permutation")
  CALL OK(ALL(reorder%IPERM(reorder%PERM) .EQ. [(irow, irow=1, nrow)]), &
          msg//": IPERM is the inverse")

  matp = Permute(obj=mat, rowPERM=reorder, colPERM=reorder)
  isok = SIZE(colorPtr) .EQ. ncolor + 1 .AND. &
         colorPtr(ncolor + 1) .EQ. nrow + 1
  DO icolor = 1, ncolor
    DO irow = colorPtr(icolor), colorPtr(icolor + 1) - 1
      DO k = matp%csr%IA(irow), matp%csr%IA(irow + 1) - 1
        jcol = matp%csr%JA(k)
        isok = isok .AND. (jcol .EQ. irow .OR. &
                           jcol .LT. colorPtr(icolor) .OR. &
                           jcol .GE. colorPtr(icolor + 1))
      END DO
    END DO
  END DO
  CALL OK(isok, msg//": each color gives a diagonal block")
  CALL DEALLOCATE(matp)
END SUBROUTINE CheckOrdering

! True if perm contains each of 1, ..., SIZE(perm) once
FUNCTION IsPermutation(perm) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: perm(:)
  LOGICAL(LGT) :: ans

  LOGICAL(LGT) :: seen(SIZE(perm))
  INTEGER(I4B) :: jj

  ans = .FALSE.
  seen = .FALSE.
  DO jj = 1, SIZE(perm)
    IF (perm(jj) .LT. 1 .OR. perm(jj) .GT. SIZE(perm)) RETURN
    IF (seen(perm(jj))) RETURN
    seen(perm(jj)) = .TRUE.
  END DO
  ans = .TRUE.
END FUNCTION IsPermutation

! five-point matrix on an nx by nx grid. Node i of the grid has the number
! num(i). The coefficient jumps from 1 to 10.
SUBROUTINE GridMatrix(obj, num)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: num(n)

  INTEGER(I4B), PARAMETER :: di(4) = [0, -1, 1, 0], dj(4) = [-1, 0, 0, 1]
  INTEGER(I4B) :: i, j, ll, node, i2, j2, nnz, pos, irow
  INTEGER(I4B) :: IA(n + 1), JA(5 * n), old(n)
  REAL(DFP) :: A(5 * n), k1, k2, coeff

  DO i = 1, n
    old(num(i)) = i
  END DO

  nnz = 0
  IA(1) = 1
  DO irow = 1, n
    node = old(irow)
    i = MOD(node - 1, nx) + 1
    j = (node - 1) / nx + 1
    nnz = nnz + 1
    pos = nnz
    JA(pos) = irow
    A(pos) = 0.0_DFP
    k1 = MERGE(10.0_DFP, 1.0_DFP, i .GT. nx / 2)
    neighbours: DO ll = 1, 4
      i2 = i + di(ll)
      j2 = j + dj(ll)
      k2 = MERGE(10.0_DFP, 1.0_DFP, i2 .GT. nx / 2)
      coeff = 2.0_DFP * k1 * k2 / (k1 + k2)
      A(pos) = A(pos) + coeff
      IF (MIN(i2, j2) .LT. 1 .OR. MAX(i2, j2) .GT. nx) CYCLE neighbours
      nnz = nnz + 1
      JA(nnz) = num((j2 - 1) * nx + i2)
      A(nnz) = -coeff
    END DO neighbours
    IA(irow + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE GridMatrix

END PROGRAM main
