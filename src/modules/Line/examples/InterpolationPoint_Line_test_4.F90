!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: The vector and matrix forms of InterpolationPoint_Line read
! the same first letter of layout.
!
! Only `layout(1:1)` counts: `"V"` gives the VEFC order and `"I"` sorts
! the points. One letter and mixed case are valid.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: GaussLegendreLobatto
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: third = 1.0_DFP / 3.0_DFP
REAL(DFP) :: seg(1, 2)

seg(1, :) = [0.0_DFP, 1.0_DFP]

! Test 1: GLL, one-letter layout "V" gives the VEFC order
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:), ym(:, :)
  y = InterpolationPoint_Line(order=2_I4B, ipType=GaussLegendreLobatto, &
                              xij=[0.0_DFP, 1.0_DFP], layout="V")
  ym = InterpolationPoint_Line(order=2_I4B, ipType=GaussLegendreLobatto, &
                               xij=seg, layout="V")
  CALL OK(MAXVAL(ABS(y - [0.0_DFP, 1.0_DFP, 0.5_DFP])) < tol, &
          "GLL layout V: VEFC order")
  CALL OK(MAXVAL(ABS(y - ym(1, :))) < tol, "GLL layout V: same as matrix")
END BLOCK

! Test 2: GLL, layout "Vefc" in mixed case gives the VEFC order
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:), ym(:, :)
  y = InterpolationPoint_Line(order=2_I4B, ipType=GaussLegendreLobatto, &
                              xij=[0.0_DFP, 1.0_DFP], layout="Vefc")
  ym = InterpolationPoint_Line(order=2_I4B, ipType=GaussLegendreLobatto, &
                               xij=seg, layout="Vefc")
  CALL OK(MAXVAL(ABS(y - [0.0_DFP, 1.0_DFP, 0.5_DFP])) < tol, &
          "GLL layout Vefc: VEFC order")
  CALL OK(MAXVAL(ABS(y - ym(1, :))) < tol, &
          "GLL layout Vefc: same as matrix")
END BLOCK

! Test 3: Equidistance, one-letter layout "I" sorts the points
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:), ym(:, :)
  y = InterpolationPoint_Line(order=3_I4B, ipType=Equidistance, &
                              xij=[0.0_DFP, 1.0_DFP], layout="I")
  ym = InterpolationPoint_Line(order=3_I4B, ipType=Equidistance, &
                               xij=seg, layout="I")
  CALL OK(MAXVAL(ABS(y - [0.0_DFP, third, 2.0_DFP * third, 1.0_DFP])) &
          < tol, "Equidistance layout I: increasing")
  CALL OK(MAXVAL(ABS(y - ym(1, :))) < tol, &
          "Equidistance layout I: same as matrix")
END BLOCK

! Test 4: Equidistance, layout "Increasing" in mixed case sorts
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:), ym(:, :)
  y = InterpolationPoint_Line(order=3_I4B, ipType=Equidistance, &
                              xij=[0.0_DFP, 1.0_DFP], layout="Increasing")
  ym = InterpolationPoint_Line(order=3_I4B, ipType=Equidistance, &
                               xij=seg, layout="Increasing")
  CALL OK(MAXVAL(ABS(y - [0.0_DFP, third, 2.0_DFP * third, 1.0_DFP])) &
          < tol, "Equidistance layout Increasing: increasing")
  CALL OK(MAXVAL(ABS(y - ym(1, :))) < tol, &
          "Equidistance layout Increasing: same as matrix")
END BLOCK

END PROGRAM main
