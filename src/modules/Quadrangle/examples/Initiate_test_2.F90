!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing Initiate of a reference quadrangle with a domainName
! that is neither UNIT nor BIUNIT

PROGRAM main
USE BaseType, ONLY: ReferenceQuadrangle_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceQuadrangle_Method, ONLY: Initiate
USE ReferenceQuadrangle_Method, ONLY: RefCoord_Quadrangle
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ReferenceQuadrangle_) :: obj
REAL(DFP) :: unit(2, 4), biunit(2, 4)

unit = RefCoord_Quadrangle("UNIT")
biunit = RefCoord_Quadrangle("BIUNIT")

! Test 1: GENERAL without xij falls back to the biunit quadrangle
BLOCK
  CALL Initiate(obj=obj, nsd=2_I4B, domainName="GENERAL")
  CALL OK(ALLOCATED(obj%xij), "GENERAL: xij is allocated")
  IF (ALLOCATED(obj%xij)) THEN
    CALL OK(MAXVAL(ABS(obj%xij - biunit)) .LT. tol, &
            "GENERAL: biunit coordinates")
  END IF
  CALL OK(TRIM(obj%domainName) .EQ. "BIUNIT", "GENERAL: name is BIUNIT")
END BLOCK

! Test 2: the same for a misspelled name, with the function form
BLOCK
  obj = ReferenceQuadrangle(nsd=2_I4B, domainName="UNITT")
  CALL OK(ALLOCATED(obj%xij), "misspelled name: xij is allocated")
  CALL OK(TRIM(obj%domainName) .EQ. "BIUNIT", &
          "misspelled name: name is BIUNIT")
END BLOCK

! Test 3: the known names work in any case
BLOCK
  CALL Initiate(obj=obj, nsd=2_I4B, domainName="unit")
  CALL OK(MAXVAL(ABS(obj%xij - unit)) .LT. tol, "unit: coordinates")
  CALL OK(TRIM(obj%domainName) .EQ. "UNIT", "unit: name")

  CALL Initiate(obj=obj, nsd=2_I4B, domainName="biunit")
  CALL OK(MAXVAL(ABS(obj%xij - biunit)) .LT. tol, "biunit: coordinates")
  CALL OK(TRIM(obj%domainName) .EQ. "BIUNIT", "biunit: name")
END BLOCK

END PROGRAM main
