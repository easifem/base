! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

SUBMODULE(CSRMatrix_DiagonalScalingMethods) Methods
USE CSRMatrix_Method, ONLY: GetDiagonal
USE Display_Method, ONLY: ToString
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: stderr
USE GlobalData, ONLY: zero
USE StringUtility, ONLY: UpperCase
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                           DiagonalScaling
!----------------------------------------------------------------------------

MODULE PROCEDURE csrmat_DiagonalScaling_1
REAL(DFP), ALLOCATABLE :: diag_(:)
CALL GetDiagonal(obj=obj, diag=diag_)
CALL DiagonalScaling(obj=obj, diag=diag_, OPERATOR=OPERATOR, side=side)
IF (ALLOCATED(diag_)) DEALLOCATE (diag_)
END PROCEDURE csrmat_DiagonalScaling_1

!----------------------------------------------------------------------------
!                                                           DiagonalScaling
!----------------------------------------------------------------------------

MODULE PROCEDURE csrmat_DiagonalScaling_2
INTEGER(I4B) :: ii, jj
CHARACTER(:), ALLOCATABLE :: op, side0
REAL(DFP) :: avar

! side and OPERATOR are matched without regard to case
IF (PRESENT(OPERATOR)) THEN
  op = UpperCase(TRIM(ADJUSTL(OPERATOR)))
ELSE
  op = 'SQRT'
END IF
side0 = UpperCase(TRIM(ADJUSTL(side)))

IF (op .NE. 'SQRT' .AND. op .NE. 'NONE') THEN
#ifdef DEBUG_VER
  CALL ErrorMsg(msg="unknown OPERATOR = '"//op// &
                "'; it must be SQRT or NONE; obj is not changed", &
                file=__FILE__, routine="csrmat_DiagonalScaling_2()", &
                line=__LINE__, unitno=stderr)
#endif
  RETURN
END IF

#ifdef DEBUG_VER
! LEFT reads diag(1:nrow), RIGHT reads diag(1:ncol), BOTH reads both
SELECT CASE (side0)
CASE ('LEFT')
  ii = obj%csr%nrow
CASE ('RIGHT')
  ii = obj%csr%ncol
CASE DEFAULT
  ii = MAX(obj%csr%nrow, obj%csr%ncol)
END SELECT

IF (SIZE(diag) .LT. ii) THEN
  CALL ErrorMsg(msg="SIZE(diag) = "//ToString(SIZE(diag))// &
                " is less than "//ToString(ii)//" needed for side = "// &
                side0//"; obj is not changed", &
                file=__FILE__, routine="csrmat_DiagonalScaling_2()", &
                line=__LINE__, unitno=stderr)
  RETURN
END IF
#endif

SELECT CASE (side0)

CASE ('LEFT')

  SELECT CASE (op)

  CASE ('SQRT')

    DO ii = 1, obj%csr%nrow

      DO jj = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
        IF (ABS(diag(ii)) .GT. zero) THEN
          obj%A(jj) = obj%A(jj) / SQRT(ABS(diag(ii)))
        END IF

      END DO
    END DO

  CASE ('NONE')

    DO ii = 1, obj%csr%nrow
      DO jj = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
        IF (ABS(diag(ii)) .GT. zero) THEN
          obj%A(jj) = obj%A(jj) / diag(ii)
        END IF
      END DO
    END DO

  CASE DEFAULT
    ! not reached: op is checked above

  END SELECT

CASE ('RIGHT')

  SELECT CASE (op)

  CASE ('SQRT')

    DO ii = 1, obj%csr%nrow
      DO jj = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
        avar = diag(obj%csr%JA(jj))
        IF (ABS(avar) .GT. zero) THEN
          obj%A(jj) = obj%A(jj) / SQRT(ABS(avar))
        END IF
      END DO
    END DO

  CASE ('NONE')

    DO ii = 1, obj%csr%nrow
      DO jj = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
        avar = diag(obj%csr%JA(jj))
        IF (ABS(avar) .GT. zero) THEN
          obj%A(jj) = obj%A(jj) / avar
        END IF
      END DO
    END DO

  CASE DEFAULT
    ! not reached: op is checked above

  END SELECT

CASE ('BOTH')

  SELECT CASE (op)

  CASE ('SQRT')

    DO ii = 1, obj%csr%nrow
      DO jj = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
        avar = ABS(diag(ii) * diag(obj%csr%JA(jj)))
        IF (avar .GT. zero) THEN
          obj%A(jj) = obj%A(jj) / SQRT(avar)
        END IF
      END DO
    END DO

  CASE ('NONE')

    DO ii = 1, obj%csr%nrow
      DO jj = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
        avar = diag(ii) * diag(obj%csr%JA(jj))
        IF (ABS(avar) .GT. zero) THEN
          obj%A(jj) = obj%A(jj) / avar
        END IF
      END DO
    END DO

  CASE DEFAULT
    ! not reached: op is checked above

  END SELECT

CASE DEFAULT
#ifdef DEBUG_VER
  CALL ErrorMsg(msg="unknown side = '"//side0// &
                "'; it must be LEFT, RIGHT or BOTH; obj is not changed", &
                file=__FILE__, routine="csrmat_DiagonalScaling_2()", &
                line=__LINE__, unitno=stderr)
#endif

END SELECT

END PROCEDURE csrmat_DiagonalScaling_2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
