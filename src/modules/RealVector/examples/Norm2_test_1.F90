!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Norm2(obj, dof, ...) of selected degrees of freedom, FMT_DOF
!
! Description:
!   The DOF object has two physical variables on 3 nodes:
!
!   - U: 2 space components, 2 time components (global idof 1 to 4)
!   - P: 1 space component, 1 time component (global idof 5)
!
!   Global idof of U is (timeCompo - 1) * 2 + spaceCompo.
!   In FMT_DOF the values of global idof k are at
!   (k - 1) * 3 + 1, ..., k * 3. The vector holds val(i) = i.
!   Each test compares Norm2 with the norm computed by hand.

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: DEALLOCATE
USE RealVector_Method, ONLY: Norm2
USE RealVector_Method, ONLY: RealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tNodes = 3
INTEGER(I4B), PARAMETER :: tDOF = 5
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(DOF_) :: dof
TYPE(RealVector_) :: obj
INTEGER(I4B) :: ii

CALL Initiate(obj=dof, tNodes=[tNodes, tNodes], names=["U", "P"], &
              spacecompo=[2_I4B, 1_I4B], timecompo=[2_I4B, 1_I4B], &
              storagefmt=FMT_DOF)
obj = RealVector([(REAL(ii, DFP), ii=1, tNodes * tDOF)])

! Test 1: physical variable and one local idof
BLOCK
  REAL(DFP) :: ans
  ans = Norm2(obj=obj, dof=dof, ivar=1_I4B, idof=3_I4B)
  CALL OK(ABS(ans - Expected([3_I4B])) .LT. tol, "ivar=1, idof=3")
  ans = Norm2(obj=obj, dof=dof, ivar=2_I4B, idof=1_I4B)
  CALL OK(ABS(ans - Expected([5_I4B])) .LT. tol, "ivar=2, idof=1")
END BLOCK

! Test 2: physical variable and several local idofs
BLOCK
  REAL(DFP) :: ans
  ans = Norm2(obj=obj, dof=dof, ivar=1_I4B, idof=[1_I4B, 4_I4B])
  CALL OK(ABS(ans - Expected([1_I4B, 4_I4B])) .LT. tol, &
          "ivar=1, idof=[1,4]")
END BLOCK

! Test 3: one global idof
BLOCK
  REAL(DFP) :: ans
  ans = Norm2(obj=obj, dof=dof, idof=2_I4B)
  CALL OK(ABS(ans - Expected([2_I4B])) .LT. tol, "global idof=2")
  ans = Norm2(obj=obj, dof=dof, idof=5_I4B)
  CALL OK(ABS(ans - Expected([5_I4B])) .LT. tol, "global idof=5")
END BLOCK

! Test 4: several global idofs
BLOCK
  REAL(DFP) :: ans
  ans = Norm2(obj=obj, dof=dof, idof=[2_I4B, 5_I4B])
  CALL OK(ABS(ans - Expected([2_I4B, 5_I4B])) .LT. tol, &
          "global idof=[2,5]")
END BLOCK

! Test 5: all global idofs give the norm of the whole vector
BLOCK
  REAL(DFP) :: ans
  ans = Norm2(obj=obj, dof=dof, idof=[1_I4B, 2_I4B, 3_I4B, 4_I4B, 5_I4B])
  CALL OK(ABS(ans - SQRT(SUM(obj%val**2))) .LT. tol, &
          "all global idofs")
END BLOCK

! Test 6: one space component and one time component
BLOCK
  REAL(DFP) :: ans
  ans = Norm2(obj=obj, dof=dof, ivar=1_I4B, spaceCompo=2_I4B, &
              timeCompo=1_I4B)
  CALL OK(ABS(ans - Expected([2_I4B])) .LT. tol, &
          "ivar=1, spaceCompo=2, timeCompo=1")
  ans = Norm2(obj=obj, dof=dof, ivar=2_I4B, spaceCompo=1_I4B, &
              timeCompo=1_I4B)
  CALL OK(ABS(ans - Expected([5_I4B])) .LT. tol, &
          "ivar=2, spaceCompo=1, timeCompo=1")
END BLOCK

! Test 7: one space component and several time components
BLOCK
  REAL(DFP) :: ans
  ans = Norm2(obj=obj, dof=dof, ivar=1_I4B, spaceCompo=1_I4B, &
              timeCompo=[1_I4B, 2_I4B])
  CALL OK(ABS(ans - Expected([1_I4B, 3_I4B])) .LT. tol, &
          "ivar=1, spaceCompo=1, timeCompo=[1,2]")
END BLOCK

! Test 8: several space components and one time component
BLOCK
  REAL(DFP) :: ans
  ans = Norm2(obj=obj, dof=dof, ivar=1_I4B, spaceCompo=[1_I4B, 2_I4B], &
              timeCompo=2_I4B)
  CALL OK(ABS(ans - Expected([3_I4B, 4_I4B])) .LT. tol, &
          "ivar=1, spaceCompo=[1,2], timeCompo=2")
END BLOCK

! Test 9: an empty list of idofs gives zero
BLOCK
  REAL(DFP) :: ans
  INTEGER(I4B) :: noIdof(0)
  ans = Norm2(obj=obj, dof=dof, idof=noIdof)
  CALL OK(ABS(ans) .LT. tol, "empty global idof list")
  ans = Norm2(obj=obj, dof=dof, ivar=1_I4B, idof=noIdof)
  CALL OK(ABS(ans) .LT. tol, "empty local idof list")
END BLOCK

CALL DEALLOCATE (obj)
CALL DEALLOCATE (dof)

CONTAINS

!> Norm of the values of the given global idofs, computed by hand
PURE FUNCTION Expected(gidof) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: gidof(:)
  !! global idofs
  REAL(DFP) :: ans
  INTEGER(I4B) :: jj, nn, loc
  ans = 0.0_DFP
  DO jj = 1, SIZE(gidof)
    DO nn = 1, tNodes
      loc = (gidof(jj) - 1) * tNodes + nn
      ans = ans + REAL(loc, DFP)**2
    END DO
  END DO
  ans = SQRT(ans)
END FUNCTION Expected

END PROGRAM main
