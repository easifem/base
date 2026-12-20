!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Reorder a matrix with level sets to reduce the bandwidth
!
! The unknowns are on a grid with 5 x 5 points, and each point is connected
! to its neighbours. With a bad numbering of the points, the elements of the
! matrix are far from the diagonal. A small bandwidth is important for
! solvers that store a band or a skyline.
!
! GetLevelSets visits the points level by level: first a start node, then its
! neighbours, then their neighbours, and so on. Connected points then get
! numbers that are close to each other. This is the idea of the
! Cuthill-McKee method.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetBandwidth
USE Sparsekit, ONLY: CSRPermute
USE Sparsekit, ONLY: GetLevelSets
USE Sparsekit, ONLY: GetPeripheralNode
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: m = 5 ! number of points in x and in y
INTEGER(I4B), PARAMETER :: n = m*m ! number of points
REAL(DFP) :: a(5*n), b(5*n), c(5*n)
INTEGER(I4B) :: ja(5*n), ia(n + 1), jb(5*n), ib(n + 1), jc(5*n), ic(n + 1)
INTEGER(I4B) :: perm(n), iperm(n), mask(n), riord(n), levels(n + 1)
INTEGER(I4B) :: i, init, nlev

CALL Display("## Step 1: number the points row by row")

CALL SetMatrix()
CALL ShowBandwidth(ja, ia)

CALL Display("## Step 2: use a bad numbering")

! Point i gets the number perm(i). CSRPermute moves row i to row perm(i),
! and does the same for the columns. The last argument 1 uses perm for both.
DO i = 1, n
  perm(i) = MOD(7*(i - 1), n) + 1
END DO
CALL CSRPermute(n, a, ja, ia, b, jb, ib, perm, perm, 1)
CALL ShowBandwidth(jb, ib)

CALL Display("## Step 3: find a good start node")

! A node at the border of the graph gives many small levels. mask = 1
! selects all nodes. The search starts from node 1.
mask = 1
init = 1
CALL GetPeripheralNode(n, jb, ib, init, mask, 1, nlev, riord, levels)
CALL Display(val=init, msg="start node = ")

CALL Display("## Step 4: find the level sets")

! The first level is the start node. iperm = 0 uses the natural order if the
! graph has several parts.
riord(1) = init
iperm = 0
CALL GetLevelSets(n, jb, ib, 1, iperm, mask, 1, riord, levels, nlev)
CALL Display(val=nlev, msg="number of levels = ")
DO i = 1, nlev
  CALL Display(val=riord(levels(i):levels(i + 1) - 1), &
               msg="level "//ToString(i), orient="row", full=.TRUE.)
END DO

CALL Display("## Step 5: number the nodes in this order")

! riord(i) is the old number of the node with the new number i. CSRPermute
! needs the new number of each old node, so invert the permutation.
DO i = 1, n
  perm(riord(i)) = i
END DO
CALL CSRPermute(n, b, jb, ib, c, jc, ic, perm, perm, 1)
CALL ShowBandwidth(jc, ic)

CONTAINS

! Compute and display the bandwidth of a matrix
SUBROUTINE ShowBandwidth(col, row)
  INTEGER(I4B), INTENT(IN) :: col(:)
  INTEGER(I4B), INTENT(IN) :: row(:)
  REAL(DFP) :: bndav
  INTEGER(I4B) :: ml, mu, iband
  CALL CSRGetBandwidth(n, col, row, ml, mu, iband, bndav)
  CALL Display(val=ml, msg="lower bandwidth = ")
  CALL Display(val=mu, msg="upper bandwidth = ")
  CALL Display(val=bndav, msg="average width of a row = ")
END SUBROUTINE ShowBandwidth

! Store the matrix in CSR format, row by row
SUBROUTINE SetMatrix()
  INTEGER(I4B) :: ix, iy, i, k
  k = 1
  DO iy = 1, m
    DO ix = 1, m
      i = (iy - 1)*m + ix ! number of this point
      ia(i) = k
      ! The columns are in increasing order
      IF (iy .GT. 1) CALL AddElement(k, i - m, -1.0_DFP)
      IF (ix .GT. 1) CALL AddElement(k, i - 1, -1.0_DFP)
      CALL AddElement(k, i, 4.0_DFP)
      IF (ix .LT. m) CALL AddElement(k, i + 1, -1.0_DFP)
      IF (iy .LT. m) CALL AddElement(k, i + m, -1.0_DFP)
    END DO
  END DO
  ia(n + 1) = k
END SUBROUTINE SetMatrix

! Add an element at position k, and move k to the next position
SUBROUTINE AddElement(k, col, val)
  INTEGER(I4B), INTENT(INOUT) :: k
  INTEGER(I4B), INTENT(IN) :: col
  REAL(DFP), INTENT(IN) :: val
  ja(k) = col
  a(k) = val
  k = k + 1
END SUBROUTINE AddElement

END PROGRAM main
