!> author: Vikas Sharma, Ph. D.
! date: 2026-12-30
! summary: Epsilon of SIPG, IIPG and NIPG

PROGRAM main
USE BaseType, ONLY: opt => TypeInteriorPenaltyOpt
USE GlobalData, ONLY: DFP
USE InteriorPenaltyUtility, ONLY: IpgEpsilon
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL OK(ABS(IpgEpsilon(opt%sipgMethod) + 1.0_DFP) .LT. tol, "SIPG: -1")
CALL OK(ABS(IpgEpsilon(opt%iipgMethod)) .LT. tol, "IIPG: 0")
CALL OK(ABS(IpgEpsilon(opt%nipgMethod) - 1.0_DFP) .LT. tol, "NIPG: 1")

END PROGRAM main
