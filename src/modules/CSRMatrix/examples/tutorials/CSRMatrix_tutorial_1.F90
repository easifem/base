!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Make a sparse matrix and read its values
!
! This tutorial uses the matrix
!
!   A = | 4 1 0 0 |
!       | 2 5 3 0 |
!       | 0 0 6 0 |
!       | 7 0 0 8 |
!
! CSRMatrix_ stores only the eight nonzero elements. The tutorial makes the
! matrix in two ways. Use the first one if you have the three CSR arrays.
! Use the second one if you know the pattern first and the values later, as
! in the finite element method.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: Convert
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Get
USE CSRMatrix_Method, ONLY: GetNNZ
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Set
USE CSRMatrix_Method, ONLY: SetSparsity
USE CSRMatrix_Method, ONLY: Shape
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat, mat2
REAL(DFP), ALLOCATABLE :: dense(:, :)

CALL Display("## Step 1: make the matrix from the CSR arrays")

! A has the values and JA has their columns, row by row. IA(i) is the
! position where row i starts. The last value of IA is SIZE(A) + 1.
CALL Initiate(obj=mat, &
              A=[4.0_DFP, 1.0_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, 6.0_DFP, &
                 7.0_DFP, 8.0_DFP], &
              JA=[1, 2, 1, 2, 3, 3, 1, 4], &
              IA=[1, 3, 6, 7, 9])

CALL Display(val=Shape(mat), msg="rows and columns", orient="row")
CALL Display(val=GetNNZ(mat), msg="stored elements = ")

! A dense copy is good for a look at a small matrix
CALL Convert(To=dense, From=mat)
CALL Display(val=dense, msg="A")

CALL Display("## Step 2: read single values")

CALL Display(val=Get(mat, 2_I4B, 3_I4B), msg="A(2, 3) = ")
! The value of an element that is not stored is zero
CALL Display(val=Get(mat, 1_I4B, 4_I4B), msg="A(1, 4) = ")

CALL Display("## Step 3: make the matrix from its pattern")

CALL Initiate(obj=mat2, nrow=4_I4B, ncol=4_I4B)

! Give the columns of each row, in any order. You can call the routine
! several times for the same row, and repeat a column.
CALL SetSparsity(obj=mat2, row=1_I4B, col=[2_I4B, 1_I4B])
CALL SetSparsity(obj=mat2, row=2_I4B, col=[1_I4B, 2_I4B])
CALL SetSparsity(obj=mat2, row=2_I4B, col=[2_I4B, 3_I4B])
CALL SetSparsity(obj=mat2, row=3_I4B, col=[3_I4B])
CALL SetSparsity(obj=mat2, row=4_I4B, col=[1_I4B, 4_I4B])

! The call without row and col is necessary. It sorts the columns, removes
! the repeated ones, and allocates the values, which are zero.
CALL SetSparsity(mat2)
CALL Display(val=GetNNZ(mat2), msg="stored elements = ")

CALL Display("## Step 4: set the values")

CALL Set(obj=mat2, irow=1_I4B, icolumn=1_I4B, VALUE=4.0_DFP)
CALL Set(obj=mat2, irow=1_I4B, icolumn=2_I4B, VALUE=1.0_DFP)
CALL Set(obj=mat2, irow=2_I4B, icolumn=1_I4B, VALUE=2.0_DFP)
CALL Set(obj=mat2, irow=2_I4B, icolumn=2_I4B, VALUE=5.0_DFP)
CALL Set(obj=mat2, irow=2_I4B, icolumn=3_I4B, VALUE=3.0_DFP)
CALL Set(obj=mat2, irow=3_I4B, icolumn=3_I4B, VALUE=6.0_DFP)
CALL Set(obj=mat2, irow=4_I4B, icolumn=1_I4B, VALUE=7.0_DFP)
CALL Set(obj=mat2, irow=4_I4B, icolumn=4_I4B, VALUE=8.0_DFP)

! This element is not in the pattern. The routine ignores it, and gives no
! error message.
CALL Set(obj=mat2, irow=1_I4B, icolumn=4_I4B, VALUE=9.0_DFP)

CALL Convert(To=dense, From=mat2)
CALL Display(val=dense, msg="the same matrix")

CALL DEALLOCATE(mat)
CALL DEALLOCATE(mat2)

END PROGRAM main
