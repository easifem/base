!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Set with an invalid storageFMT sets nothing
!
! Description:
!   Regression test for issue #990. The matrix has 3 nodes and one
!   scalar variable, so it is 3x3, and every entry is in the pattern.
!   Set(obj, nodenum, value, storageFMT) with storageFMT = 5, which is
!   neither FMT_NODES nor FMT_DOF, must leave the matrix unchanged.
!   In debug mode it also prints an error message.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Set
USE DOF_Method, ONLY: DOF_Initiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: VALUE(2, 2)
INTEGER(I4B) :: ii, jj

CALL Initiate(obj=mat, A=[(REAL(ii, DFP), ii=1, n * n)], &
              IA=[((ii - 1) * n + 1, ii=1, n + 1)], &
              JA=[((jj, jj=1, n), ii=1, n)], ncol=n)
CALL DOF_Initiate(obj=mat%csr%idof, tNodes=[n], names=["U"], &
                  spacecompo=[1], timecompo=[1], storageFMT=FMT_DOF)
CALL DOF_Initiate(obj=mat%csr%jdof, tNodes=[n], names=["U"], &
                  spacecompo=[1], timecompo=[1], storageFMT=FMT_DOF)

VALUE = -1.0_DFP
CALL Set(obj=mat, nodenum=[1, 2], VALUE=VALUE, storageFMT=5)

CALL OK(ALL(mat%A .EQ. [(REAL(ii, DFP), ii=1, n * n)]), &
        "Set with invalid storageFMT: matrix unchanged")

CALL DEALLOCATE(mat)

END PROGRAM main
