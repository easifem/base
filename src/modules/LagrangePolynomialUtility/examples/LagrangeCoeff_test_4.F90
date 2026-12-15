!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: LagrangeCoeff on a point gives the single coefficient 1

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Point
USE LagrangePolynomialUtility, ONLY: LagrangeCoeff
USE LagrangePolynomialUtility, ONLY: LagrangeCoeff_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: xij(1, 1), v(1, 1)
INTEGER(I4B) :: ipiv(1)

xij = 0.0_DFP
v = 1.0_DFP
ipiv = 1

! Test 1: the i form
BLOCK
  REAL(DFP) :: c(1)
  INTEGER(I4B) :: tsize
  c = LagrangeCoeff(order=0_I4B, elemType=Point, i=1_I4B, xij=xij)
  CALL OK(c(1) .EQ. 1.0_DFP, "i form: coefficient is 1")
  c = -9.0_DFP
  CALL LagrangeCoeff_(order=0_I4B, elemType=Point, i=1_I4B, xij=xij, &
                      ans=c, tsize=tsize)
  CALL OK(tsize .EQ. 1_I4B .AND. c(1) .EQ. 1.0_DFP, &
          "i form, subroutine: tsize=1, coefficient is 1")
END BLOCK

! Test 2: the form without i
BLOCK
  REAL(DFP) :: c(1, 1)
  INTEGER(I4B) :: nrow, ncol
  c = LagrangeCoeff(order=0_I4B, elemType=Point, xij=xij)
  CALL OK(c(1, 1) .EQ. 1.0_DFP, "all form: coefficient is 1")
  c = -9.0_DFP
  CALL LagrangeCoeff_(order=0_I4B, elemType=Point, xij=xij, ans=c, &
                      nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 1_I4B .AND. ncol .EQ. 1_I4B .AND. &
          c(1, 1) .EQ. 1.0_DFP, &
          "all form, subroutine: nrow=ncol=1, coefficient is 1")
END BLOCK

! Test 3: the v form
BLOCK
  REAL(DFP) :: c(1)
  INTEGER(I4B) :: tsize
  c = LagrangeCoeff(order=0_I4B, elemType=Point, i=1_I4B, v=v, &
                    isVandermonde=.TRUE._LGT)
  CALL OK(c(1) .EQ. 1.0_DFP, "v form: coefficient is 1")
  c = -9.0_DFP
  CALL LagrangeCoeff_(order=0_I4B, elemType=Point, i=1_I4B, v=v, &
                      isVandermonde=.TRUE._LGT, ans=c, tsize=tsize)
  CALL OK(tsize .EQ. 1_I4B .AND. c(1) .EQ. 1.0_DFP, &
          "v form, subroutine: tsize=1, coefficient is 1")
END BLOCK

! Test 4: the v and ipiv form
BLOCK
  REAL(DFP) :: c(1)
  INTEGER(I4B) :: tsize
  c = LagrangeCoeff(order=0_I4B, elemType=Point, i=1_I4B, v=v, ipiv=ipiv)
  CALL OK(c(1) .EQ. 1.0_DFP, "ipiv form: coefficient is 1")
  c = -9.0_DFP
  CALL LagrangeCoeff_(order=0_I4B, elemType=Point, i=1_I4B, v=v, &
                      ipiv=ipiv, ans=c, tsize=tsize)
  CALL OK(tsize .EQ. 1_I4B .AND. c(1) .EQ. 1.0_DFP, &
          "ipiv form, subroutine: tsize=1, coefficient is 1")
END BLOCK

END PROGRAM main
