!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing GetValue_ with an unknown storageFMT
!
! For a storageFMT that is neither DOF_FMT nor NODES_FMT, GetValue_
! sets nrow and ncol to 0 and does not write VALUE.
! A debug build also prints an error message.

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NODES_FMT
USE RealVector_Method, ONLY: GetValue_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(DOF_) :: dofobj
TYPE(RealVector_) :: obj
REAL(DFP) :: ans(4, 4)
INTEGER(I4B) :: nrow, ncol, badFMT

badFMT = MAX(DOF_FMT, NODES_FMT) + 1

CALL Initiate(obj=dofobj, tNodes=[3, 3], names=["P", "U"], &
              spacecompo=[-1, 2], timecompo=[1, 1], storagefmt=DOF_FMT)

obj%val = [11.0_DFP, 12.0_DFP, 13.0_DFP, &
           21.0_DFP, 22.0_DFP, 23.0_DFP, &
           31.0_DFP, 32.0_DFP, 33.0_DFP]

! Test 1: some nodes
BLOCK
  ans = 0.0_DFP
  nrow = -1
  ncol = -1
  CALL GetValue_(obj=obj, dofobj=dofobj, idof=[1, 3], VALUE=ans, &
                 nrow=nrow, ncol=ncol, storageFMT=badFMT, nodenum=[3, 1])
  CALL OK(ALL([nrow, ncol] .EQ. [0, 0]), &
          "GetValue_: unknown storageFMT, nodes, shape")
  CALL OK(ALL(ABS(ans) .LT. tol), &
          "GetValue_: unknown storageFMT, nodes, VALUE unchanged")
END BLOCK

! Test 2: all nodes
BLOCK
  ans = 0.0_DFP
  nrow = -1
  ncol = -1
  CALL GetValue_(obj=obj, dofobj=dofobj, idof=[1, 3], VALUE=ans, &
                 nrow=nrow, ncol=ncol, storageFMT=badFMT)
  CALL OK(ALL([nrow, ncol] .EQ. [0, 0]), &
          "GetValue_: unknown storageFMT, all nodes, shape")
  CALL OK(ALL(ABS(ans) .LT. tol), &
          "GetValue_: unknown storageFMT, all nodes, VALUE unchanged")
END BLOCK

DEALLOCATE (obj%val)

END PROGRAM main
