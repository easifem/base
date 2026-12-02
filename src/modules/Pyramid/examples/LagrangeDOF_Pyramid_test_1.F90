!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing LagrangeDOF_Pyramid, LagrangeInDOF_Pyramid,
! GetTotalDOF_Pyramid and GetTotalInDOF_Pyramid

PROGRAM main
USE GlobalData, ONLY: I4B
USE PyramidInterpolationUtility, ONLY: GetTotalDOF_Pyramid
USE PyramidInterpolationUtility, ONLY: GetTotalInDOF_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeDOF_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeInDOF_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! A pyramid of order p has 1 + 4 + ... + (p+1)**2 nodes.
INTEGER(I4B), PARAMETER :: tdof(4) = [5, 14, 30, 55]
! Interior nodes: total nodes minus 5 vertices, 8*(p-1) edge nodes,
! (p-1)**2 base nodes and 4*(p-1)*(p-2)/2 side-face nodes.
INTEGER(I4B), PARAMETER :: indof(4) = [0, 0, 1, 5]

! Test 1: total number of Lagrange nodes
BLOCK
  INTEGER(I4B) :: p
  LOGICAL :: isok
  isok = .TRUE.
  DO p = 1, 4
    isok = isok .AND. LagrangeDOF_Pyramid(order=p) == tdof(p)
  END DO
  CALL OK(isok, "LagrangeDOF_Pyramid: orders 1 to 4")
END BLOCK

! Test 2: number of interior Lagrange nodes
BLOCK
  INTEGER(I4B) :: p
  LOGICAL :: isok
  isok = .TRUE.
  DO p = 1, 4
    isok = isok .AND. LagrangeInDOF_Pyramid(order=p) == indof(p)
  END DO
  CALL OK(isok, "LagrangeInDOF_Pyramid: orders 1 to 4")
END BLOCK

! Test 3: GetTotalDOF_Pyramid and GetTotalInDOF_Pyramid for H1 Lagrange
BLOCK
  INTEGER(I4B) :: p
  LOGICAL :: isok
  isok = .TRUE.
  DO p = 1, 4
    isok = isok .AND. GetTotalDOF_Pyramid(order=p, baseContinuity="H1", &
                                    baseInterpolation="LAGRANGE") == tdof(p)
  END DO
  CALL OK(isok, "GetTotalDOF_Pyramid: orders 1 to 4")
  isok = .TRUE.
  DO p = 1, 4
    isok = isok .AND. GetTotalInDOF_Pyramid(order=p, baseContinuity="H1", &
                                   baseInterpolation="LAGRANGE") == indof(p)
  END DO
  CALL OK(isok, "GetTotalInDOF_Pyramid: orders 1 to 4")
END BLOCK
END PROGRAM main
