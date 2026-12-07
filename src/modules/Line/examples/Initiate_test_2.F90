!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: An unknown domain name without xij falls back to BIUNIT.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceLine_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Equidistance
USE ReferenceLine_Method, ONLY: HighOrderElement_Line
USE ReferenceLine_Method, ONLY: Initiate
USE ReferenceLine_Method, ONLY: ReferenceLine
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: Initiate with GENERAL and no xij
BLOCK
  TYPE(ReferenceLine_) :: obj
  CALL Initiate(obj=obj, nsd=1_I4B, domainName="GENERAL")
  CALL OK(ALLOCATED(obj%xij), "GENERAL: xij is allocated")
  CALL OK(TRIM(obj%domainName) == "BIUNIT", "GENERAL: name is BIUNIT")
  CALL OK(MAXVAL(ABS(obj%xij(1, :) - [-1.0_DFP, 1.0_DFP])) < tol, &
          "GENERAL: BIUNIT coordinates")
END BLOCK

! Test 2: the reproducer of the issue, ReferenceLine then a high order line
BLOCK
  TYPE(ReferenceLine_) :: obj
  TYPE(ReferenceElement_) :: high
  obj = ReferenceLine(nsd=1_I4B, domainName="GENERAL")
  CALL HighOrderElement_Line(refelem=obj, order=2_I4B, obj=high, &
                             ipType=Equidistance)
  CALL OK(ALL(SHAPE(high%xij) == [1, 3]), "high order xij is 1 by 3")
  CALL OK(MAXVAL(ABS(high%xij(1, :) - [-1.0_DFP, 1.0_DFP, 0.0_DFP])) &
          < tol, "high order nodes on [-1, 1]")
END BLOCK

! Test 3: an unknown name such as "xyz"
BLOCK
  TYPE(ReferenceLine_) :: obj
  obj = ReferenceLine(nsd=2_I4B, domainName="xyz")
  CALL OK(TRIM(obj%domainName) == "BIUNIT", "xyz: name is BIUNIT")
  CALL OK(MAXVAL(ABS(obj%xij(1, :) - [-1.0_DFP, 1.0_DFP])) < tol, &
          "xyz: BIUNIT coordinates")
END BLOCK

END PROGRAM main
