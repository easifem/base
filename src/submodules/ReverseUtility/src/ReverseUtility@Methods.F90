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

SUBMODULE(ReverseUtility) Methods
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                    Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Int8_R1
INTEGER(INT8) :: temp
#include "./Reverse/ReverseVector.F90"
END PROCEDURE Reverse_Int8_R1

!----------------------------------------------------------------------------
!                                                                    Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Int16_R1
INTEGER(INT16) :: temp
#include "./Reverse/ReverseVector.F90"
END PROCEDURE Reverse_Int16_R1

!----------------------------------------------------------------------------
!                                                                    Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Int32_R1
INTEGER(INT32) :: temp
#include "./Reverse/ReverseVector.F90"
END PROCEDURE Reverse_Int32_R1

!----------------------------------------------------------------------------
!                                                                    Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Int64_R1
INTEGER(INT64) :: temp
#include "./Reverse/ReverseVector.F90"
END PROCEDURE Reverse_Int64_R1

!----------------------------------------------------------------------------
!                                                                     Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Real32_R1
REAL(REAL32) :: temp
#include "./Reverse/ReverseVector.F90"
END PROCEDURE Reverse_Real32_R1

!----------------------------------------------------------------------------
!                                                                     Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Real64_R1
REAL(REAL64) :: temp
#include "./Reverse/ReverseVector.F90"
END PROCEDURE Reverse_Real64_R1

!----------------------------------------------------------------------------
!                                                                     Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Int8_R2
INTEGER(INT8) :: temp
#include "./Reverse/ReverseMatrix.F90"
END PROCEDURE Reverse_Int8_R2

!----------------------------------------------------------------------------
!                                                                     Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Int16_R2
INTEGER(INT16) :: temp
#include "./Reverse/ReverseMatrix.F90"
END PROCEDURE Reverse_Int16_R2

!----------------------------------------------------------------------------
!                                                                     Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Int32_R2
INTEGER(INT32) :: temp
#include "./Reverse/ReverseMatrix.F90"
END PROCEDURE Reverse_Int32_R2

!----------------------------------------------------------------------------
!                                                                     Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Int64_R2
INTEGER(INT64) :: temp
#include "./Reverse/ReverseMatrix.F90"
END PROCEDURE Reverse_Int64_R2

!----------------------------------------------------------------------------
!                                                                     Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Real32_R2
REAL(REAL32) :: temp
#include "./Reverse/ReverseMatrix.F90"
END PROCEDURE Reverse_Real32_R2

!----------------------------------------------------------------------------
!                                                                     Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Real64_R2
REAL(REAL64) :: temp
#include "./Reverse/ReverseMatrix.F90"
END PROCEDURE Reverse_Real64_R2

!----------------------------------------------------------------------------
!                                                                     Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Int8_R3
INTEGER(INT8) :: temp
#include "./Reverse/ReverseRank3.F90"
END PROCEDURE Reverse_Int8_R3

!----------------------------------------------------------------------------
!                                                                     Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Int16_R3
INTEGER(INT16) :: temp
#include "./Reverse/ReverseRank3.F90"
END PROCEDURE Reverse_Int16_R3

!----------------------------------------------------------------------------
!                                                                     Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Int32_R3
INTEGER(INT32) :: temp
#include "./Reverse/ReverseRank3.F90"
END PROCEDURE Reverse_Int32_R3

!----------------------------------------------------------------------------
!                                                                     Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Int64_R3
INTEGER(INT64) :: temp
#include "./Reverse/ReverseRank3.F90"
END PROCEDURE Reverse_Int64_R3

!----------------------------------------------------------------------------
!                                                                    Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Real64_R3
REAL(REAL64) :: temp
#include "./Reverse/ReverseRank3.F90"
END PROCEDURE Reverse_Real64_R3

!----------------------------------------------------------------------------
!                                                                    Reverse
!----------------------------------------------------------------------------

MODULE PROCEDURE Reverse_Real32_R3
REAL(REAL32) :: temp
#include "./Reverse/ReverseRank3.F90"
END PROCEDURE Reverse_Real32_R3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
