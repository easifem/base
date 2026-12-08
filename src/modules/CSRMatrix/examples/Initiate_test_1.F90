!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Initiate a CSR matrix from its shape (Initiate1)
!
! Description:
!   Initiate(obj, ncol, nrow, idof, jdof, matrixProp, nnz) makes an
!   empty matrix. IA has nrow + 1 entries, JA and A have nnz entries.
!   Without idof and jdof, the row DOF has nrow nodes and the column
!   DOF has ncol nodes. With idof and jdof, they are copied.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetNNZ
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Shape
USE CSRMatrix_Method, ONLY: TotalDimension
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE DOF_Method, ONLY: OPERATOR(.tNodes.)
USE GlobalData, ONLY: NODES_FMT
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat

! Test 1: shape and nnz, no DOF
BLOCK
  CALL Initiate(obj=mat, ncol=4, nrow=3, matrixProp="UNSYM", nnz=6)

  CALL OK(ALL(Shape(mat) .EQ. [3, 4]), "Initiate1: shape")
  CALL OK(GetNNZ(mat) .EQ. 6, "Initiate1: nnz")
  CALL OK(SIZE(mat%A) .EQ. 6, "Initiate1: size of A is nnz")
  CALL OK(SIZE(mat%csr%IA) .EQ. 4, "Initiate1: size of IA is nrow + 1")
  CALL OK(SIZE(mat%csr%JA) .EQ. 6, "Initiate1: size of JA is nnz")
  CALL OK(mat%csr%isInitiated, "Initiate1: csr is initiated")
  CALL OK(mat%csrOwnership, "Initiate1: csr is owned")
  CALL OK(TotalDimension(mat) .EQ. 2, "Initiate1: total dimension 2")
  CALL OK(TRIM(mat%matrixProp) .EQ. "UNSYM", "Initiate1: matrixProp")
  CALL OK((.tNodes.mat%csr%idof) .EQ. 3, "Initiate1: idof has nrow nodes")
  CALL OK((.tNodes.mat%csr%jdof) .EQ. 4, "Initiate1: jdof has ncol nodes")
END BLOCK

! Test 2: with row and column DOF
!   two variables in rows (2 + 1 nodes), one variable in columns
BLOCK
  TYPE(DOF_) :: idof, jdof

  CALL Initiate(obj=idof, tNodes=[2, 1], names=["U", "P"], &
                spacecompo=[1, 1], timecompo=[1, 1], storageFMT=NODES_FMT)
  CALL Initiate(obj=jdof, tNodes=[4], names=["V"], spacecompo=[1], &
                timecompo=[1], storageFMT=NODES_FMT)

  CALL Initiate(obj=mat, ncol=4, nrow=3, idof=idof, jdof=jdof, &
                matrixProp="SYM")

  CALL OK(ALL(Shape(mat) .EQ. [3, 4]), "Initiate1 with DOF: shape")
  CALL OK(GetNNZ(mat) .EQ. 0, "Initiate1 with DOF: nnz is 0")
  CALL OK(TRIM(mat%matrixProp) .EQ. "SYM", "Initiate1 with DOF: SYM")
  CALL OK((.tNodes.mat%csr%idof) .EQ. 3, "Initiate1 with DOF: idof nodes")
  CALL OK((.tNodes.mat%csr%jdof) .EQ. 4, "Initiate1 with DOF: jdof nodes")

  CALL DEALLOCATE(idof)
  CALL DEALLOCATE(jdof)
END BLOCK

CALL DEALLOCATE(mat)
END PROGRAM main
