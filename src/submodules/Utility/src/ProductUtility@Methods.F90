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

!> author: Vikas Sharma, Ph. D.
! date: 22 March 2021
! summary: This submodule contains OuterProd

SUBMODULE(ProductUtility) Methods
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                               OTimesTilda
!----------------------------------------------------------------------------

MODULE PROCEDURE OTimesTilda1
INTEGER(I4B) :: sa(2), sb(2)
INTEGER(I4B) :: ii, jj, pp, qq

sa = SHAPE(a)
sb = SHAPE(b)

nrow = sa(1) * sb(1)
ncol = sa(2) * sb(2)

! Do not let NaN or Inf in the old ans reach the result
IF (anscoeff .EQ. 0.0_DFP) ans(1:nrow, 1:ncol) = 0.0_DFP

DO jj = 1, sa(2)
  DO qq = 1, sb(2)
    DO ii = 1, sa(1)
      DO pp = 1, sb(1)
        ans((ii - 1) * sb(1) + pp, (jj - 1) * sb(2) + qq) = &
          anscoeff * ans((ii - 1) * sb(1) + pp, (jj - 1) * sb(2) + qq) + &
          scale * a(ii, jj) * b(pp, qq)
      END DO
    END DO
  END DO
END DO

END PROCEDURE OTimesTilda1

!----------------------------------------------------------------------------
!                                                                OTimesTilda
!----------------------------------------------------------------------------

MODULE PROCEDURE OTimesTilda2
INTEGER(I4B) :: sa, sb
INTEGER(I4B) :: ii, jj

sa = SIZE(a)
sb = SIZE(b)

tsize = sa * sb

! Do not let NaN or Inf in the old ans reach the result
IF (anscoeff .EQ. 0.0_DFP) ans(1:tsize) = 0.0_DFP

DO ii = 1, sa
  DO jj = 1, sb
    ans((ii - 1) * sb + jj) = &
      anscoeff * ans((ii - 1) * sb + jj) + scale * a(ii) * b(jj)
  END DO
END DO

END PROCEDURE OTimesTilda2

!----------------------------------------------------------------------------
!                                                               OTimesTilda
!----------------------------------------------------------------------------

MODULE PROCEDURE OTimesTilda3
INTEGER(I4B) :: sa(2), sb(2)
INTEGER(I4B) :: ii, jj, pp, qq

sa(1) = SIZE(a)
sa(2) = SIZE(b)
sb(1) = SIZE(c)
sb(2) = SIZE(d)

nrow = sa(1) * sb(1)
ncol = sa(2) * sb(2)

! Do not let NaN or Inf in the old ans reach the result
IF (anscoeff .EQ. 0.0_DFP) ans(1:nrow, 1:ncol) = 0.0_DFP

DO jj = 1, sa(2)
  DO qq = 1, sb(2)
    DO ii = 1, sa(1)
      DO pp = 1, sb(1)
        ans((ii - 1) * sb(1) + pp, (jj - 1) * sb(2) + qq) = &
          anscoeff * ans((ii - 1) * sb(1) + pp, (jj - 1) * sb(2) + qq) + &
          scale * a(ii) * b(jj) * c(pp) * d(qq)
      END DO
    END DO
  END DO
END DO

END PROCEDURE OTimesTilda3

!----------------------------------------------------------------------------
!                                                                 VectorProd
!----------------------------------------------------------------------------

MODULE PROCEDURE vectorProduct_1
c(1) = a(2) * b(3) - a(3) * b(2)
c(2) = a(3) * b(1) - a(1) * b(3)
c(3) = a(1) * b(2) - a(2) * b(1)
END PROCEDURE vectorProduct_1

!----------------------------------------------------------------------------
!                                                                 VectorProd
!----------------------------------------------------------------------------

MODULE PROCEDURE vectorProduct_2
c(1) = a(2) * b(3) - a(3) * b(2)
c(2) = a(3) * b(1) - a(1) * b(3)
c(3) = a(1) * b(2) - a(2) * b(1)
END PROCEDURE vectorProduct_2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r1
INTEGER(I4B) :: ii, jj

DO jj = 1, SIZE(b)
  DO ii = 1, SIZE(a)
    ans(ii, jj) = a(ii) * b(jj)
  END DO
END DO
END PROCEDURE OuterProd_r1r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r1_
INTEGER(I4B) :: ii, jj

nrow = SIZE(a)
ncol = SIZE(b)

! Do not let NaN or Inf in the old ans reach the result
IF (anscoeff .EQ. 0.0_DFP) ans(1:nrow, 1:ncol) = 0.0_DFP

DO jj = 1, ncol
  DO ii = 1, nrow
    ans(ii, jj) = anscoeff * ans(ii, jj) + scale * a(ii) * b(jj)
  END DO
END DO
END PROCEDURE OuterProd_r1r1_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE SafeOuterProd_r1r1_
INTEGER(I4B) :: ii, jj

nrow = sizeA
ncol = sizeB

! Do not let NaN or Inf in the old ans reach the result
IF (anscoeff .EQ. 0.0_DFP) ans(1:nrow, 1:ncol) = 0.0_DFP

DO jj = 1, sizeB
  DO ii = 1, sizeA
    ans(ii, jj) = anscoeff * ans(ii, jj) + scale * a(ii) * b(jj)
  END DO
END DO
END PROCEDURE SafeOuterProd_r1r1_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE SafeOuterProd_r1r1b_
INTEGER(I4B) :: ii, jj

nrow = rowA
ncol = rowB

! Do not let NaN or Inf in the old ans reach the result
IF (anscoeff .EQ. 0.0_DFP) ans(1:nrow, 1:ncol) = 0.0_DFP

DO jj = 1, rowB
  DO ii = 1, rowA
    ans(ii, jj) = anscoeff * ans(ii, jj) + scale * a(ii, iColA) * b(jj, iColB)
  END DO
END DO
END PROCEDURE SafeOuterProd_r1r1b_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r1s_
INTEGER(I4B) :: ii, jj
REAL(DFP) :: s

IF (sym) THEN
  nrow = SIZE(a)
  ncol = SIZE(b)
  s = 0.5_DFP * scale

  ! Do not let NaN or Inf in the old ans reach the result
  IF (anscoeff .EQ. 0.0_DFP) ans(1:nrow, 1:ncol) = 0.0_DFP

  DO jj = 1, ncol
    DO ii = 1, nrow
      ans(ii, jj) = anscoeff * ans(ii, jj) + s * a(ii) * b(jj) + &
                    s * b(ii) * a(jj)
    END DO
  END DO

  RETURN
END IF

CALL OuterProd_(a=a, b=b, ans=ans, anscoeff=anscoeff, scale=scale, &
                nrow=nrow, ncol=ncol)

END PROCEDURE OuterProd_r1r1s_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r1s
INTEGER(I4B) :: ii, jj

IF (sym) THEN
  DO jj = 1, SIZE(b)
    DO ii = 1, SIZE(a)
      ans(ii, jj) = 0.5_DFP * a(ii) * b(jj) + 0.5_DFP * b(ii) * a(jj)
    END DO
  END DO
  RETURN
END IF

DO jj = 1, SIZE(b)
  DO ii = 1, SIZE(a)
    ans(ii, jj) = a(ii) * b(jj)
  END DO
END DO
END PROCEDURE OuterProd_r1r1s

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r2
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 2)
  ans(:, :, ii) = OuterProd(a, b(:, ii))
END DO
END PROCEDURE OuterProd_r1r2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r2_
INTEGER(I4B) :: ii
dim1 = SIZE(a)
dim2 = SIZE(b, 1)
dim3 = SIZE(b, 2)
DO ii = 1, dim3
  CALL OuterProd_(a=a, b=b(1:dim2, ii), ans=ans(1:dim1, 1:dim2, ii), &
                  anscoeff=anscoeff, scale=scale, &
                  nrow=dim1, ncol=dim2)
END DO
END PROCEDURE OuterProd_r1r2_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r3
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 3)
  ans(:, :, :, ii) = OuterProd(a, b(:, :, ii))
END DO
END PROCEDURE OuterProd_r1r3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r4
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 4)
  ans(:, :, :, :, ii) = OuterProd(a, b(:, :, :, ii))
END DO
END PROCEDURE OuterProd_r1r4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r5
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 5)
  ans(:, :, :, :, :, ii) = OuterProd(a, b(:, :, :, :, ii))
END DO
END PROCEDURE OuterProd_r1r5

!--------------------------------------------------------------------
!
!--------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r2r1
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 1)
  ans(:, :, ii) = a * b(ii)
END DO
END PROCEDURE OuterProd_r2r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r2r1_
INTEGER(I4B) :: ii
dim1 = SIZE(a, 1)
dim2 = SIZE(a, 2)
dim3 = SIZE(b)

! Do not let NaN or Inf in the old ans reach the result
IF (anscoeff .EQ. 0.0_DFP) ans(1:dim1, 1:dim2, 1:dim3) = 0.0_DFP

DO ii = 1, dim3
  ans(1:dim1, 1:dim2, ii) = anscoeff * ans(1:dim1, 1:dim2, ii) + &
                            scale * a(1:dim1, 1:dim2) * b(ii)
END DO
END PROCEDURE OuterProd_r2r1_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r2r2
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 2)
  ans(:, :, :, ii) = OuterProd(a, b(:, ii))
END DO
END PROCEDURE OuterProd_r2r2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r2r2_
INTEGER(I4B) :: ii

dim1 = SIZE(a, 1)
dim2 = SIZE(a, 2)
dim3 = SIZE(b, 1)
dim4 = SIZE(b, 2)

DO ii = 1, dim4
  CALL OuterProd_( &
    a=a, b=b(:, ii), ans=ans(:, :, :, ii), anscoeff=anscoeff, &
    scale=scale, dim1=dim1, dim2=dim2, dim3=dim3)
END DO
END PROCEDURE OuterProd_r2r2_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r2r3
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 3)
  ans(:, :, :, :, ii) = OuterProd(a, b(:, :, ii))
END DO
END PROCEDURE OuterProd_r2r3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r2r4
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 4)
  ans(:, :, :, :, :, ii) = OuterProd(a, b(:, :, :, ii))
END DO
END PROCEDURE OuterProd_r2r4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r3r1
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 1)
  ans(:, :, :, ii) = a(:, :, :) * b(ii)
END DO
END PROCEDURE OuterProd_r3r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r3r2
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 2)
  ans(:, :, :, :, ii) = OuterProd(a, b(:, ii))
END DO
END PROCEDURE OuterProd_r3r2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r3r3
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 3)
  ans(:, :, :, :, :, ii) = OuterProd(a, b(:, :, ii))
END DO
END PROCEDURE OuterProd_r3r3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r4r1
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 1)
  ans(:, :, :, :, ii) = a * b(ii)
END DO
END PROCEDURE OuterProd_r4r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r4r2
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 2)
  ans(:, :, :, :, :, ii) = OuterProd(a, b(:, ii))
END DO
END PROCEDURE OuterProd_r4r2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r5r1
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b)
  ans(:, :, :, :, :, ii) = a * b(ii)
END DO
END PROCEDURE OuterProd_r5r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r1r1
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r1r1r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! ans(i, j, k) = anscoeff * ans + scale * (a(i) * b(j)) * c(k))
MODULE PROCEDURE OuterProd_r1r1r1_
REAL(DFP) :: scale0
INTEGER(I4B) :: kk

dim1 = SIZE(a)
dim2 = SIZE(b)
dim3 = SIZE(c)

DO kk = 1, dim3
  scale0 = scale * c(kk)
  CALL OuterProd_(a=a, b=b, ans=ans(:, :, kk), nrow=dim1, ncol=dim2, &
                  anscoeff=anscoeff, scale=scale0)
END DO
END PROCEDURE OuterProd_r1r1r1_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r1r2
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r1r1r2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r1r2_
INTEGER(I4B) :: ii

dim1 = SIZE(a)
dim2 = SIZE(b)
dim3 = SIZE(c, 1)
dim4 = SIZE(c, 2)

DO ii = 1, dim4
  CALL OuterProd_(a=a, b=b, c=c(:, ii), ans=ans(:, :, :, ii), &
                  dim1=dim1, dim2=dim2, dim3=dim3, anscoeff=anscoeff, &
                  scale=scale)
END DO
END PROCEDURE OuterProd_r1r1r2_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r1r3
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r1r1r3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r1r4
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r1r1r4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r2r1
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r1r2r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r2r2
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r1r2r2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r2r3
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r1r2r3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r3r1
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r1r3r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r3r2
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r1r3r2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r4r1
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r1r4r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r2r1r1
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r2r1r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! ans = OuterProd(OuterProd(a, b), c)
MODULE PROCEDURE OuterProd_r2r1r1_
REAL(DFP) :: scale0
INTEGER(I4B) :: kk

dim1 = SIZE(a, 1)
dim2 = SIZE(a, 2)
dim3 = SIZE(b)
dim4 = SIZE(c)

DO kk = 1, dim4
  scale0 = scale * c(kk)
  CALL OuterProd_(a=a, b=b, ans=ans(:, :, :, kk), dim1=dim1, dim2=dim2, &
                  dim3=dim3, anscoeff=anscoeff, scale=scale0)
END DO
END PROCEDURE OuterProd_r2r1r1_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r2r1r2
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r2r1r2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r2r1r3
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r2r1r3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r2r2r1
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r2r2r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r2r2r2
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r2r2r2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r3r1r1
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r3r1r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r3r1r2
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r3r1r2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r3r2r1
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r3r2r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r4r1r1
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd_r4r1r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r1r1r1
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd_r1r1r1r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r1r1r2
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd_r1r1r1r2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r1r1r3
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd_r1r1r1r3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r1r2r1
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd_r1r1r2r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r1r2r2
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd_r1r1r2r2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r1r3r1
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd_r1r1r3r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r2r1r1
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd_r1r2r1r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r2r1r2
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd_r1r2r1r2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r2r2r1
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd_r1r2r2r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r1r3r1r1
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd_r1r3r1r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r2r1r1r1
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd_r2r1r1r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r2r1r1r2
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd_r2r1r1r2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r2r1r2r1
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd_r2r1r2r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r2r2r1r1
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd_r2r2r1r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_r3r1r1r1
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd_r3r1r1r1

END SUBMODULE Methods
