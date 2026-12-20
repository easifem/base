!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Add, multiply and scale matrices
!
! This tutorial uses the matrices
!
!   A = | 2 1 0 |   B = | 1 0 0 |
!       | 0 3 0 |       | 0 1 2 |
!       | 4 0 5 |       | 0 0 1 |
!
! The number of elements of a sum or a product is not known before. A count
! routine finds it, so that you can allocate the result.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRAddCount
USE Sparsekit, ONLY: CSRAddScaledSorted
USE Sparsekit, ONLY: CSRAddSorted
USE Sparsekit, ONLY: CSRMatMul
USE Sparsekit, ONLY: CSRMatMulCount
USE Sparsekit, ONLY: CSRScaleColumns
USE Sparsekit, ONLY: CSRScaleRows
USE Sparsekit, ONLY: CSRShiftDiagonal
USE Sparsekit, ONLY: CSRToDense
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3 ! number of rows and columns
REAL(DFP) :: a(5), b(4), as(8)
REAL(DFP), ALLOCATABLE :: c(:)
INTEGER(I4B) :: ja(5), ia(n + 1), jb(4), ib(n + 1), jas(8), ias(n + 1)
INTEGER(I4B), ALLOCATABLE :: jc(:)
INTEGER(I4B) :: ic(n + 1), ndegr(n), iw(n), nnz, ierr

a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 2, 2, 1, 3]
ia = [1, 3, 4, 6]

b = [1.0_DFP, 1.0_DFP, 2.0_DFP, 1.0_DFP]
jb = [1, 2, 3, 3]
ib = [1, 2, 4, 5]

CALL ShowMatrix("A", a, ja, ia)
CALL ShowMatrix("B", b, jb, ib)

CALL Display("## Step 1: C = A + B")

! Count the elements of each row (ndegr) and of the matrix (nnz)
CALL CSRAddCount(n, n, ja, ia, jb, ib, ndegr, nnz, iw)
CALL Display(val=ndegr, msg="elements in each row", orient="row", full=.TRUE.)
CALL Display(val=nnz, msg="nnz = ")
ALLOCATE (c(nnz), jc(nnz))

! The columns of A and B are in order, so C has the same property. Use
! CSRAdd if they are not in order. The argument 1 also computes the values.
CALL CSRAddSorted(n, n, 1, a, ja, ia, b, jb, ib, c, jc, ic, nnz, ierr)
IF (ierr .NE. 0) ERROR STOP "CSRAddSorted failed"
CALL ShowMatrix("C = A + B", c, jc, ic)

CALL Display("## Step 2: C = A - 2 B")

! C has the same pattern, so the arrays are large enough
CALL CSRAddScaledSorted(n, n, a, ja, ia, -2.0_DFP, b, jb, ib, c, jc, ic, &
  nnz, ierr)
IF (ierr .NE. 0) ERROR STOP "CSRAddScaledSorted failed"
CALL ShowMatrix("C = A - 2 B", c, jc, ic)

! C(1, 1) is 2 - 2 = 0, but the matrix still stores this element
CALL Display(val=ic(n + 1) - 1, msg="stored elements = ")

CALL Display("## Step 3: C = A B")

CALL CSRMatMulCount(n, n, n, ja, ia, jb, ib, ndegr, nnz, iw)
CALL Display(val=nnz, msg="nnz = ")
DEALLOCATE (c, jc)
ALLOCATE (c(nnz), jc(nnz))

CALL CSRMatMul(n, n, 1, a, ja, ia, b, jb, ib, c, jc, ic, nnz, iw, ierr)
IF (ierr .NE. 0) ERROR STOP "CSRMatMul failed"
CALL ShowMatrix("C = A B", c, jc, ic)

CALL Display("## Step 4: scale the rows and the columns of A")

! Multiply row 1 by 1, row 2 by 10 and row 3 by 100. The argument 1 also
! copies the structure of A to the result.
CALL CSRScaleRows(n, 1, a, ja, ia, [1.0_DFP, 10.0_DFP, 100.0_DFP], as, jas, &
  ias)
CALL ShowMatrix("scaled rows", as, jas, ias)

! The same for the columns
CALL CSRScaleColumns(n, 1, a, ja, ia, [1.0_DFP, 10.0_DFP, 100.0_DFP], as, &
  jas, ias)
CALL ShowMatrix("scaled columns", as, jas, ias)

CALL Display("## Step 5: add 10 to the diagonal of B")

! This changes the matrix in place. The routine adds missing diagonal
! elements, so the arrays need room for n more elements. This is why the
! copy of B in as and jas is larger than B.
as(1:4) = b
jas(1:4) = jb
ias = ib
CALL CSRShiftDiagonal(n, as, jas, ias, 10.0_DFP, iw)
CALL ShowMatrix("B + 10 I", as, jas, ias)

CONTAINS

! Display a CSR matrix as a dense matrix
SUBROUTINE ShowMatrix(msg, val, col, row)
  CHARACTER(*), INTENT(IN) :: msg
  REAL(DFP), INTENT(IN) :: val(:)
  INTEGER(I4B), INTENT(IN) :: col(:)
  INTEGER(I4B), INTENT(IN) :: row(:)
  REAL(DFP) :: dense(n, n)
  INTEGER(I4B) :: ierr0
  CALL CSRToDense(n, n, val, col, row, dense, n, ierr0)
  IF (ierr0 .NE. 0) ERROR STOP "CSRToDense failed"
  CALL Display(val=dense, msg=msg)
END SUBROUTINE ShowMatrix

END PROGRAM main
