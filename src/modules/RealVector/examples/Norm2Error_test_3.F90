!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Norm2Error(obj, dofobj, idofobj, obj2, dofobj2, idofobj2)
!   for one global degree of freedom
!
! Description:
!   Two physical variables: U (3 nodes, 2 space components) and P
!   (3 nodes, 1 component). The global degrees of freedom are
!   1 (U1), 2 (U2) and 3 (P). The nodal values are
!   U1 = [1, 2, 3], U2 = [4, 5, 6], P = [7, 8, 9].
!   obj stores them in FMT_NODES, obj2 stores perturbed values in
!   FMT_DOF. The errors are 3, 4 and 12.

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: Norm2Error
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(DOF_) :: dofN, dofD
TYPE(RealVector_) :: obj, obj2

CALL Initiate(obj=dofN, tNodes=[3_I4B, 3_I4B], names=["U", "P"], &
              spacecompo=[2_I4B, 1_I4B], timecompo=[1_I4B, 1_I4B], &
              storagefmt=FMT_NODES)
CALL Initiate(obj=dofD, tNodes=[3_I4B, 3_I4B], names=["U", "P"], &
              spacecompo=[2_I4B, 1_I4B], timecompo=[1_I4B, 1_I4B], &
              storagefmt=FMT_DOF)

! node-wise: (U1, U2, P) at node 1, then node 2, then node 3
obj%val = [1.0_DFP, 4.0_DFP, 7.0_DFP, 2.0_DFP, 5.0_DFP, 8.0_DFP, &
           3.0_DFP, 6.0_DFP, 9.0_DFP]
! dof-wise: U1(1:3), U2(1:3), P(1:3), perturbed by
! [1, 2, 2], [0, 0, 4] and [0, 12, 0]
obj2%val = [2.0_DFP, 4.0_DFP, 5.0_DFP, 4.0_DFP, 5.0_DFP, 10.0_DFP, &
            7.0_DFP, 20.0_DFP, 9.0_DFP]

! Test 1: global degree of freedom 1 (U1)
BLOCK
  REAL(DFP) :: ans
  ans = Norm2Error(obj=obj, dofobj=dofN, idofobj=1_I4B, obj2=obj2, &
                   dofobj2=dofD, idofobj2=1_I4B)
  CALL OK(ABS(ans - 3.0_DFP) .LT. tol, "idof 1: error is 3")
END BLOCK

! Test 2: global degree of freedom 2 (U2)
BLOCK
  REAL(DFP) :: ans
  ans = Norm2Error(obj=obj, dofobj=dofN, idofobj=2_I4B, obj2=obj2, &
                   dofobj2=dofD, idofobj2=2_I4B)
  CALL OK(ABS(ans - 4.0_DFP) .LT. tol, "idof 2: error is 4")
END BLOCK

! Test 3: global degree of freedom 3 (P)
BLOCK
  REAL(DFP) :: ans
  ans = Norm2Error(obj=obj, dofobj=dofN, idofobj=3_I4B, obj2=obj2, &
                   dofobj2=dofD, idofobj2=3_I4B)
  CALL OK(ABS(ans - 12.0_DFP) .LT. tol, "idof 3: error is 12")
END BLOCK

! Test 4: a vector compared with itself gives zero error
BLOCK
  REAL(DFP) :: ans
  ans = Norm2Error(obj=obj2, dofobj=dofD, idofobj=3_I4B, obj2=obj2, &
                   dofobj2=dofD, idofobj2=3_I4B)
  CALL OK(ABS(ans) .LT. tol, "same vector: error is zero")
END BLOCK

CALL DEALLOCATE (dofN)
CALL DEALLOCATE (dofD)

END PROGRAM main
