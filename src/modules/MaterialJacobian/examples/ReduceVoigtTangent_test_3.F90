!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Plane stress with a singular out-of-plane block
!
! Out-of-plane components that do not couple with the in-plane ones do
! not change the plane stress tangent, so their stiffness can be zero
! (easifem/base#371).

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: VoigtFormPlaneStress
USE MaterialJacobian_Method, ONLY: IsotropicTangent
USE MaterialJacobian_Method, ONLY: ReduceVoigtTangent
USE MaterialJacobian_Method, ONLY: ReduceVoigtTangent_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: inPlane(3) = [1, 2, 4]
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: lam = 1.5_DFP
REAL(DFP), PARAMETER :: mu = 0.5_DFP
REAL(DFP) :: C(6, 6), expected(3, 3)

C = IsotropicTangent(lam, mu)
C(5, 5) = 0.0_DFP
C(6, 6) = 0.0_DFP

! only the component 33 couples with the in-plane ones
expected = C(inPlane, inPlane)
expected(1:2, 1:2) = expected(1:2, 1:2) - lam * lam / (lam + 2.0_DFP * mu)

! Test 1: zero transverse shear stiffness
BLOCK
  REAL(DFP), ALLOCATABLE :: C2(:, :)

  C2 = ReduceVoigtTangent(C, VoigtFormPlaneStress)
  CALL OK(MAXVAL(ABS(C2 - expected)) .LT. tol, &
          "zero shear stiffness: ReduceVoigtTangent")
END BLOCK

! Test 2: the same with the subroutine
BLOCK
  REAL(DFP) :: C2(3, 3)
  INTEGER(I4B) :: nrow, ncol

  CALL ReduceVoigtTangent_(C, VoigtFormPlaneStress, C2, nrow, ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3, &
          "zero shear stiffness: nrow and ncol")
  CALL OK(MAXVAL(ABS(C2 - expected)) .LT. tol, &
          "zero shear stiffness: ReduceVoigtTangent_")
END BLOCK

! Test 3: 23 and 13 couple with each other only, by a singular block
BLOCK
  REAL(DFP), ALLOCATABLE :: C2(:, :)
  REAL(DFP) :: Ca(6, 6)

  Ca = C
  Ca(5:6, 5:6) = 1.0_DFP
  C2 = ReduceVoigtTangent(Ca, VoigtFormPlaneStress)
  CALL OK(MAXVAL(ABS(C2 - expected)) .LT. tol, &
          "singular uncoupled 23-13 block")
END BLOCK

! Test 4: 23 couples with the in-plane components through 33
BLOCK
  REAL(DFP), ALLOCATABLE :: C2(:, :)
  REAL(DFP) :: Ca(6, 6), expected2(3, 3)

  Ca = C
  Ca(5, 5) = mu
  Ca(3, 5) = 0.2_DFP
  Ca(5, 3) = 0.2_DFP
  expected2 = C(inPlane, inPlane)
  expected2(1:2, 1:2) = expected2(1:2, 1:2) &
                        - lam * lam * mu / (Ca(3, 3) * mu - 0.04_DFP)
  C2 = ReduceVoigtTangent(Ca, VoigtFormPlaneStress)
  CALL OK(MAXVAL(ABS(C2 - expected2)) .LT. tol, &
          "indirect coupling through 33")
END BLOCK

! Test 5: no out-of-plane stiffness at all
BLOCK
  REAL(DFP), ALLOCATABLE :: C2(:, :)
  REAL(DFP) :: Ca(6, 6)

  Ca = 0.0_DFP
  Ca(inPlane, inPlane) = C(inPlane, inPlane)
  C2 = ReduceVoigtTangent(Ca, VoigtFormPlaneStress)
  CALL OK(MAXVAL(ABS(C2 - C(inPlane, inPlane))) .LT. tol, &
          "no out-of-plane stiffness")
END BLOCK

END PROGRAM main
