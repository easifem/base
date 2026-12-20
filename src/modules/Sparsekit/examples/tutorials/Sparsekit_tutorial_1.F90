!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Store a matrix in CSR format and display it
!
! This tutorial uses the matrix
!
!   A = | 4 1 0 0 |
!       | 2 5 3 0 |
!       | 0 0 6 0 |
!       | 7 0 0 8 |
!
! Half of its elements are zero. The compressed sparse row (CSR) format
! stores only the other eight, in three arrays.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: stdout
USE Sparsekit, ONLY: CSRDisplay
USE Sparsekit, ONLY: CSRGetElement
USE Sparsekit, ONLY: CSRToDense
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4 ! number of rows and columns
INTEGER(I4B), PARAMETER :: nnz = 8 ! number of nonzero elements
REAL(DFP) :: a(nnz), dense(n, n), val
INTEGER(I4B) :: ja(nnz), ia(n + 1), i, k, pos, ierr

CALL Display("## Step 1: store the matrix")

! Write the nonzero elements row by row. a has the values, and ja has the
! column of each value.
a = [4.0_DFP, 1.0_DFP, & ! row 1
     2.0_DFP, 5.0_DFP, 3.0_DFP, & ! row 2
     6.0_DFP, & ! row 3
     7.0_DFP, 8.0_DFP] ! row 4
ja = [1, 2, &
      1, 2, 3, &
      3, &
      1, 4]

! ia(i) is the position in a and ja where row i starts. The last value is
! nnz + 1, so row i always ends at ia(i + 1) - 1.
ia = [1, 3, 6, 7, 9]

! full=.TRUE. shows all values of a long vector
CALL Display(val=a, msg="a", orient="row", full=.TRUE.)
CALL Display(val=ja, msg="ja", orient="row", full=.TRUE.)
CALL Display(val=ia, msg="ia", orient="row", full=.TRUE.)

CALL Display("## Step 2: visit the elements of each row")

! Most routines of Sparsekit use this double loop
DO i = 1, n
  CALL Display(val=ia(i + 1) - ia(i), &
               msg="number of elements in row "//ToString(i)//" = ")
  DO k = ia(i), ia(i + 1) - 1
    CALL Display(val=a(k), &
                 msg="  A("//ToString(i)//", "//ToString(ja(k))//") = ")
  END DO
END DO

CALL Display("## Step 3: display the matrix with CSRDisplay")

! Print the rows 1 to n on the screen. .TRUE. also prints the values.
CALL CSRDisplay(1, n, .TRUE., a, ja, ia, stdout)

CALL Display("## Step 4: display only the pattern of rows 2 and 3")

CALL CSRDisplay(2, 3, .FALSE., a, ja, ia, stdout)

CALL Display("## Step 5: get one element")

! pos is the position of the element in a. The last argument is .TRUE.
! because the columns are in increasing order within each row.
val = CSRGetElement(2, 3, a, ja, ia, pos, .TRUE.)
CALL Display(val=val, msg="A(2, 3) = ")
CALL Display(val=pos, msg="position of A(2, 3) = ")

! The matrix does not store A(1, 4). The value is then 0, and pos is 0.
val = CSRGetElement(1, 4, a, ja, ia, pos, .TRUE.)
CALL Display(val=val, msg="A(1, 4) = ")
CALL Display(val=pos, msg="position of A(1, 4) = ")

CALL Display("## Step 6: convert a small matrix to a dense array")

! This is useful to check a small matrix. ierr is 0 on success.
CALL CSRToDense(n, n, a, ja, ia, dense, n, ierr)
IF (ierr .NE. 0) ERROR STOP "CSRToDense failed"
CALL Display(val=dense, msg="A")

END PROGRAM main
