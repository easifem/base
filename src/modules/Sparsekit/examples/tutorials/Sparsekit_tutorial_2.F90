!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Build a CSR matrix from COO entries, then sort and clean it
!
! A bar has four nodes and three elements in a line:
!
!   1 --- 2 --- 3 --- 4
!
! Each element has the stiffness matrix
!
!   |  1 -1 |
!   | -1  1 |
!
! The global matrix is the sum of the element matrices. The coordinate (COO)
! format makes the assembly easy: write the row, the column and the value of
! each entry, in any order. An entry can occur more than once.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: COOToCSR
USE Sparsekit, ONLY: CSRCleanUp
USE Sparsekit, ONLY: CSRSort
USE Sparsekit, ONLY: CSRToDense
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4 ! number of nodes
INTEGER(I4B), PARAMETER :: ne = 3 ! number of elements
INTEGER(I4B), PARAMETER :: nnz = 4*ne ! number of COO entries
REAL(DFP) :: ke(2, 2), val(nnz), a(nnz), dense(n, n)
INTEGER(I4B) :: ir(nnz), jc(nnz), ja(nnz), ia(n + 1), indu(n), iwk(n + 1)
INTEGER(I4B) :: node(2), iel, i, j, k, ierr

CALL Display("## Step 1: write the COO entries")

ke(1, :) = [1.0_DFP, -1.0_DFP]
ke(2, :) = [-1.0_DFP, 1.0_DFP]

k = 0
DO iel = 1, ne
  node = [iel + 1, iel] ! nodes of the element, here not in order
  DO i = 1, 2
    DO j = 1, 2
      k = k + 1
      ir(k) = node(i)
      jc(k) = node(j)
      val(k) = ke(i, j)
    END DO
  END DO
END DO

CALL Display(val=ir, msg="ir, the rows", orient="row", full=.TRUE.)
CALL Display(val=jc, msg="jc, the columns", orient="row", full=.TRUE.)
CALL Display(val=val, msg="val, the values", orient="row", full=.TRUE.)

CALL Display("## Step 2: convert to CSR")

! The rows are now in order, but the columns in a row are not. The entry
! (2, 2) occurs twice, once for each element at node 2. This is also true
! for the entry (3, 3).
CALL COOToCSR(n, nnz, val, ir, jc, a, ja, ia)
CALL Display(val=ia, msg="ia", orient="row", full=.TRUE.)
CALL Display(val=ja, msg="ja", orient="row", full=.TRUE.)
CALL Display(val=a, msg="a", orient="row", full=.TRUE.)

CALL Display("## Step 3: sort the columns of each row")

! .TRUE. also moves the values. The duplicates are now next to each other.
CALL CSRSort(n, a, ja, ia, .TRUE.)
CALL Display(val=ja, msg="ja", orient="row", full=.TRUE.)
CALL Display(val=a, msg="a", orient="row", full=.TRUE.)

CALL Display("## Step 4: add the duplicates")

! job = 1 adds the duplicates and keeps the order of the columns. The second
! argument is not zero, so the routine also removes zeros. With job = 3, the
! routine also sorts the columns, and you do not need CSRSort.
CALL CSRCleanUp(1, 1, n, a, ja, ia, indu, iwk)

! The matrix is now smaller. ia(n + 1) - 1 is the new number of elements.
k = ia(n + 1) - 1
CALL Display(val=k, msg="number of elements = ")
CALL Display(val=ia, msg="ia", orient="row", full=.TRUE.)
CALL Display(val=ja(1:k), msg="ja", orient="row", full=.TRUE.)
CALL Display(val=a(1:k), msg="a", orient="row", full=.TRUE.)

CALL Display("## Step 5: check the matrix")

CALL CSRToDense(n, n, a, ja, ia, dense, n, ierr)
IF (ierr .NE. 0) ERROR STOP "CSRToDense failed"
CALL Display(val=dense, msg="stiffness matrix")

END PROGRAM main
