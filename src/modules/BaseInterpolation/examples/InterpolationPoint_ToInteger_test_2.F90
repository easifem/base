!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing InterpolationPoint_ToInteger for triangle point names

PROGRAM main
USE BaseInterpolation_Method, ONLY: InterpolationPoint_ToChar
USE BaseInterpolation_Method, ONLY: InterpolationPoint_ToInteger
USE BaseType, ONLY: ip => TypeQuadratureOpt
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: names of the triangle points
CALL OK(InterpolationPoint_ToInteger("ChenBabuska") .EQ. &
        ip%ChenBabuska, "ToInteger: ChenBabuska")
CALL OK(InterpolationPoint_ToInteger("Hesthaven") .EQ. &
        ip%Hesthaven, "ToInteger: Hesthaven")
CALL OK(InterpolationPoint_ToInteger("Fekete") .EQ. &
        ip%Feket, "ToInteger: Fekete")
CALL OK(InterpolationPoint_ToInteger("BlythPozLegendre") .EQ. &
        ip%BlythPozLegendre, "ToInteger: BlythPozLegendre")
CALL OK(InterpolationPoint_ToInteger("BlythPozChebyshev") .EQ. &
        ip%BlythPozChebyshev, "ToInteger: BlythPozChebyshev")
CALL OK(InterpolationPoint_ToInteger("IsaacLegendre") .EQ. &
        ip%IsaacLegendre, "ToInteger: IsaacLegendre")
CALL OK(InterpolationPoint_ToInteger("IsaacChebyshev") .EQ. &
        ip%IsaacChebyshev, "ToInteger: IsaacChebyshev")

! Test 2: the old spelling Feket gives the Fekete code
CALL OK(InterpolationPoint_ToInteger("FEKET") .EQ. ip%Feket, &
        "ToInteger: old spelling FEKET")

! Test 3: ToChar and ToInteger are inverse for the triangle codes
BLOCK
  INTEGER(I4B) :: names(7), ii

  names = [ip%ChenBabuska, ip%Hesthaven, ip%Feket, &
           ip%BlythPozLegendre, ip%BlythPozChebyshev, &
           ip%IsaacLegendre, ip%IsaacChebyshev]

  DO ii = 1, SIZE(names)
    CALL OK(InterpolationPoint_ToInteger( &
            InterpolationPoint_ToChar(names(ii))) .EQ. names(ii), &
            "ToInteger: round trip of "// &
            InterpolationPoint_ToChar(names(ii)))
    CALL OK(InterpolationPoint_ToInteger( &
            InterpolationPoint_ToChar(names(ii), isUpper=.TRUE.)) &
            .EQ. names(ii), "ToInteger: upper case round trip of "// &
            InterpolationPoint_ToChar(names(ii)))
  END DO
END BLOCK

END PROGRAM main
