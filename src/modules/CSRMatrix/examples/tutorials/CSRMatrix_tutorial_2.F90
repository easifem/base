!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Multiply a sparse matrix with a vector, and get its parts
!
! This tutorial uses the matrix of tutorial 1:
!
!   A = | 4 1 0 0 |
!       | 2 5 3 0 |
!       | 0 0 6 0 |
!       | 7 0 0 8 |
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: Convert
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetColumn
USE CSRMatrix_Method, ONLY: GetDiagonal
USE CSRMatrix_Method, ONLY: GetLowerTriangle
USE CSRMatrix_Method, ONLY: GetRow
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE CSRMatrix_Method, ONLY: Scal
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4  ! number of rows and columns
TYPE(CSRMatrix_) :: mat, part, total
REAL(DFP) :: x(n), y(n)
REAL(DFP), ALLOCATABLE :: dense(:, :), diag(:)

CALL Initiate(obj=mat, &
              A=[4.0_DFP, 1.0_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, 6.0_DFP, &
                 7.0_DFP, 8.0_DFP], &
              JA=[1, 2, 1, 2, 3, 3, 1, 4], &
              IA=[1, 3, 6, 7, 9])
x = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]

CALL Display("## Step 1: products with a vector")

CALL MatVec(obj=mat, x=x, y=y)
CALL Display(val=y, msg="y = A x", orient="row")

! addContribution keeps the old values of y. This is good for a residual.
y = 100.0_DFP
CALL MatVec(obj=mat, x=x, y=y, addContribution=.TRUE., scale=-1.0_DFP)
CALL Display(val=y, msg="y = 100 - A x", orient="row")

! There is no need to make the transposed matrix
CALL MatVec(obj=mat, x=x, y=y, isTranspose=.TRUE.)
CALL Display(val=y, msg="y = A^T x", orient="row")

CALL Display("## Step 2: rows, columns and the diagonal")

! A row is fast to get, because its elements are next to each other
CALL GetRow(obj=mat, irow=2_I4B, VALUE=y)
CALL Display(val=y, msg="row 2", orient="row")

! A column is slow to get, because the routine must search all the rows
CALL GetColumn(obj=mat, iColumn=1_I4B, VALUE=y)
CALL Display(val=y, msg="column 1", orient="row")

CALL GetDiagonal(obj=mat, diag=diag)
CALL Display(val=diag, msg="diagonal", orient="row")

CALL Display("## Step 3: parts of the matrix")

CALL GetLowerTriangle(obj=mat, L=part)
CALL Convert(To=dense, From=part)
CALL Display(val=dense, msg="lower triangle, with the diagonal")

! The block with the rows 1 to 2 and the columns 2 to 4
CALL Initiate(obj=part, obj2=mat, i1=1_I4B, i2=2_I4B, j1=2_I4B, j2=4_I4B)
CALL Convert(To=dense, From=part)
CALL Display(val=dense, msg="A(1:2, 2:4)")

CALL Display("## Step 4: scale and add")

! part = 2 A
CALL Initiate(obj=part, obj2=mat)
CALL Scal(obj=part, a=2.0_DFP)

! total = A + 10 part = 21 A. The two patterns can be different.
CALL Initiate(obj=total, obj1=mat, obj2=part, scale=10.0_DFP)
CALL Convert(To=dense, From=total)
CALL Display(val=dense, msg="A + 10 (2 A)")

CALL DEALLOCATE(mat)
CALL DEALLOCATE(part)
CALL DEALLOCATE(total)

END PROGRAM main
