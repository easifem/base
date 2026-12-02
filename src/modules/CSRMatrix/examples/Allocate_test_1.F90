!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Allocate a CSR matrix from its shape
!
! Description:
!   ALLOCATE(obj, dims, matrixProp) initiates an empty matrix with
!   dims(1) rows and dims(2) columns. No entry is stored, so nnz is 0.
!   The row DOF has dims(1) nodes and the column DOF has dims(2) nodes.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ALLOCATE
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetNNZ
USE CSRMatrix_Method, ONLY: Shape
USE CSRMatrix_Method, ONLY: TotalDimension
USE DOF_Method, ONLY: OPERATOR(.tNodes.)
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat

CALL ALLOCATE(mat, [3, 4], "SYM")

! Test 1: shape and number of stored entries
CALL OK(ALL(Shape(mat) .EQ. [3, 4]), "Allocate: shape is dims")
CALL OK(GetNNZ(mat) .EQ. 0, "Allocate: nnz is 0")
CALL OK(SIZE(mat%A) .EQ. 0, "Allocate: A has size 0")

! Test 2: state of the object
CALL OK(mat%csr%isInitiated, "Allocate: csr is initiated")
CALL OK(mat%csrOwnership, "Allocate: csr is owned")
CALL OK(TotalDimension(mat) .EQ. 2, "Allocate: total dimension is 2")
CALL OK(TRIM(mat%matrixProp) .EQ. "SYM", "Allocate: matrixProp is SYM")

! Test 3: row and column DOF
CALL OK((.tNodes.mat%csr%idof) .EQ. 3, "Allocate: idof has dims(1) nodes")
CALL OK((.tNodes.mat%csr%jdof) .EQ. 4, "Allocate: jdof has dims(2) nodes")

! Test 4: matrixProp is not given, the default is UNSYM
CALL ALLOCATE(mat, [2, 2])
CALL OK(TRIM(mat%matrixProp) .EQ. "UNSYM", "Allocate: default UNSYM")

CALL DEALLOCATE(mat)
END PROGRAM main
