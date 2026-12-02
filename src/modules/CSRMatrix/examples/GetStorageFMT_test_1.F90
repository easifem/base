!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetStorageFMT, GetMatrixProp and GetDOFPointer of a CSR
! matrix
!
! Description:
!   The row DOF object (idof) has two components of "U" on 3 nodes,
!   stored in FMT_DOF. The column DOF object (jdof) has one component of
!   "P" on 3 nodes, stored in FMT_NODES. The matrix is 6 by 3. The
!   storage format, the matrix property and the DOF pointers are read
!   back. A matrix built from IA, JA and A has the default values.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetDOFPointer
USE CSRMatrix_Method, ONLY: GetMatrixProp
USE CSRMatrix_Method, ONLY: GetStorageFMT
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: OPERATOR(.MatrixProp.)
USE CSRMatrix_Method, ONLY: OPERATOR(.StorageFMT.)
USE DOF_Method, ONLY: DOFInitiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_), TARGET :: mat
TYPE(DOF_) :: dofr, dofc

CALL DOFInitiate(obj=dofr, tNodes=[3_I4B], names=["U"], &
                 spacecompo=[2_I4B], timecompo=[1_I4B], storagefmt=FMT_DOF)
CALL DOFInitiate(obj=dofc, tNodes=[3_I4B], names=["P"], &
                 spacecompo=[1_I4B], timecompo=[1_I4B], &
                 storagefmt=FMT_NODES)
CALL Initiate(obj=mat, nrow=6_I4B, ncol=3_I4B, idof=dofr, jdof=dofc, &
              matrixProp="SYM")

! Test 1: GetStorageFMT, i = 1 gives the row format, i = 2 the column
! format
BLOCK
  CALL OK(GetStorageFMT(mat, 1_I4B) .EQ. FMT_DOF, &
          "GetStorageFMT: rows in FMT_DOF")
  CALL OK(GetStorageFMT(mat, 2_I4B) .EQ. FMT_NODES, &
          "GetStorageFMT: columns in FMT_NODES")
  CALL OK((mat.StorageFMT.1_I4B) .EQ. FMT_DOF, &
          ".StorageFMT.: rows in FMT_DOF")
END BLOCK

! Test 2: GetMatrixProp returns the property given to Initiate
BLOCK
  CALL OK(GetMatrixProp(mat) .EQ. "SYM", "GetMatrixProp: SYM")
  CALL OK((.MatrixProp.mat) .EQ. "SYM", ".MatrixProp.: SYM")
END BLOCK

! Test 3: GetDOFPointer points to the row and column DOF objects
BLOCK
  CLASS(DOF_), POINTER :: dofp

  dofp => GetDOFPointer(mat, 1_I4B)
  CALL OK(ASSOCIATED(dofp, mat%csr%idof), &
          "GetDOFPointer: i = 1 points to idof")
  CALL OK(dofp%storageFMT .EQ. FMT_DOF, &
          "GetDOFPointer: idof is in FMT_DOF")

  dofp => GetDOFPointer(mat, 2_I4B)
  CALL OK(ASSOCIATED(dofp, mat%csr%jdof), &
          "GetDOFPointer: i = 2 points to jdof")
  CALL OK(dofp%storageFMT .EQ. FMT_NODES, &
          "GetDOFPointer: jdof is in FMT_NODES")

  NULLIFY (dofp)
END BLOCK

CALL DEALLOCATE(mat)

! Test 4: a matrix built from IA, JA and A has the default values
BLOCK
  TYPE(CSRMatrix_) :: mat2

  CALL Initiate(obj=mat2, A=[1.0_DFP, 2.0_DFP], IA=[1_I4B, 2_I4B, 3_I4B], &
                JA=[1_I4B, 2_I4B])

  CALL OK(GetStorageFMT(mat2, 1_I4B) .EQ. FMT_NODES, &
          "default: rows in FMT_NODES")
  CALL OK(GetStorageFMT(mat2, 2_I4B) .EQ. FMT_NODES, &
          "default: columns in FMT_NODES")
  CALL OK(GetMatrixProp(mat2) .EQ. "UNSYM", "default: UNSYM")

  CALL DEALLOCATE(mat2)
END BLOCK

END PROGRAM main
