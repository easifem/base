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
!                                                              OTimesTilda_
!----------------------------------------------------------------------------

MODULE PROCEDURE OTimesTilda_1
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

END PROCEDURE OTimesTilda_1

!----------------------------------------------------------------------------
!                                                               OTimesTilda_
!----------------------------------------------------------------------------

MODULE PROCEDURE OTimesTilda_2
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

END PROCEDURE OTimesTilda_2

!----------------------------------------------------------------------------
!                                                              OTimesTilda_
!----------------------------------------------------------------------------

MODULE PROCEDURE OTimesTilda_3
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

END PROCEDURE OTimesTilda_3

!----------------------------------------------------------------------------
!                                                                 VectorProd
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorProduct1
c(1) = a(2) * b(3) - a(3) * b(2)
c(2) = a(3) * b(1) - a(1) * b(3)
c(3) = a(1) * b(2) - a(2) * b(1)
END PROCEDURE VectorProduct1

!----------------------------------------------------------------------------
!                                                                 VectorProd
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorProduct2
c(1) = a(2) * b(3) - a(3) * b(2)
c(2) = a(3) * b(1) - a(1) * b(3)
c(3) = a(1) * b(2) - a(2) * b(1)
END PROCEDURE VectorProduct2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd1
INTEGER(I4B) :: ii, jj

DO jj = 1, SIZE(b)
  DO ii = 1, SIZE(a)
    ans(ii, jj) = a(ii) * b(jj)
  END DO
END DO
END PROCEDURE OuterProd1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_1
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
END PROCEDURE OuterProd_1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_2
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
END PROCEDURE OuterProd_2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_3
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
END PROCEDURE OuterProd_3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_4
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

END PROCEDURE OuterProd_4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd2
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
END PROCEDURE OuterProd2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd3
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 2)
  ans(:, :, ii) = OuterProd(a, b(:, ii))
END DO
END PROCEDURE OuterProd3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_5
INTEGER(I4B) :: ii
dim1 = SIZE(a)
dim2 = SIZE(b, 1)
dim3 = SIZE(b, 2)
DO ii = 1, dim3
  CALL OuterProd_(a=a, b=b(1:dim2, ii), ans=ans(1:dim1, 1:dim2, ii), &
                  anscoeff=anscoeff, scale=scale, &
                  nrow=dim1, ncol=dim2)
END DO
END PROCEDURE OuterProd_5

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd4
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 3)
  ans(:, :, :, ii) = OuterProd(a, b(:, :, ii))
END DO
END PROCEDURE OuterProd4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd5
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 4)
  ans(:, :, :, :, ii) = OuterProd(a, b(:, :, :, ii))
END DO
END PROCEDURE OuterProd5

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd6
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 5)
  ans(:, :, :, :, :, ii) = OuterProd(a, b(:, :, :, :, ii))
END DO
END PROCEDURE OuterProd6

!--------------------------------------------------------------------
!
!--------------------------------------------------------------------

MODULE PROCEDURE OuterProd7
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 1)
  ans(:, :, ii) = a * b(ii)
END DO
END PROCEDURE OuterProd7

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_6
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
END PROCEDURE OuterProd_6

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd8
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 2)
  ans(:, :, :, ii) = OuterProd(a, b(:, ii))
END DO
END PROCEDURE OuterProd8

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_7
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
END PROCEDURE OuterProd_7

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd9
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 3)
  ans(:, :, :, :, ii) = OuterProd(a, b(:, :, ii))
END DO
END PROCEDURE OuterProd9

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd10
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 4)
  ans(:, :, :, :, :, ii) = OuterProd(a, b(:, :, :, ii))
END DO
END PROCEDURE OuterProd10

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd11
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 1)
  ans(:, :, :, ii) = a(:, :, :) * b(ii)
END DO
END PROCEDURE OuterProd11

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd12
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 2)
  ans(:, :, :, :, ii) = OuterProd(a, b(:, ii))
END DO
END PROCEDURE OuterProd12

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd13
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 3)
  ans(:, :, :, :, :, ii) = OuterProd(a, b(:, :, ii))
END DO
END PROCEDURE OuterProd13

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd14
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 1)
  ans(:, :, :, :, ii) = a * b(ii)
END DO
END PROCEDURE OuterProd14

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd15
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b, 2)
  ans(:, :, :, :, :, ii) = OuterProd(a, b(:, ii))
END DO
END PROCEDURE OuterProd15

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd16
INTEGER(I4B) :: ii
DO ii = 1, SIZE(b)
  ans(:, :, :, :, :, ii) = a * b(ii)
END DO
END PROCEDURE OuterProd16

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd17
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd17

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! ans(i, j, k) = anscoeff * ans + scale * (a(i) * b(j)) * c(k))
MODULE PROCEDURE OuterProd_8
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
END PROCEDURE OuterProd_8

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd18
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd18

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd_9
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
END PROCEDURE OuterProd_9

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd19
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd19

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd20
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd20

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd21
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd21

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd22
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd22

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd23
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd23

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd24
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd24

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd25
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd25

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd26
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd26

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd27
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd27

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! ans = OuterProd(OuterProd(a, b), c)
MODULE PROCEDURE OuterProd_10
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
END PROCEDURE OuterProd_10

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd28
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd28

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd29
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd29

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd30
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd30

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd31
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd31

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd32
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd32

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd33
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd33

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd34
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd34

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd35
ans = OuterProd(OuterProd(a, b), c)
END PROCEDURE OuterProd35

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd36
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd36

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd37
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd37

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd38
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd38

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd39
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd39

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd40
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd40

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd41
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd41

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd42
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd42

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd43
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd43

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd44
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd44

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd45
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd45

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd46
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd46

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd47
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd47

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd48
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd48

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd49
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd49

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OuterProd50
ans = OuterProd(OuterProd(a, OuterProd(b, c)), d)
END PROCEDURE OuterProd50

END SUBMODULE Methods
