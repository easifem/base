!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find the band with a given part of the elements

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetBandPart
USE Test_Method, ONLY: OK
IMPLICIT NONE

! A matrix with four rows and 10 elements. The main diagonal has four of
! them, and the diagonals next to it have two each.
INTEGER(I4B) :: ia(5), dist(7), band

ia = [1, 4, 6, 8, 11]
dist = [0, 1, 2, 4, 2, 1, 0]

! Test 1: 40 percent of the elements are on the main diagonal
CALL CSRGetBandPart(4, ia, dist, 40, band)
CALL OK(band .EQ. 0, "40 percent")

! Test 2: three diagonals have exactly 80 percent
CALL CSRGetBandPart(4, ia, dist, 80, band)
CALL OK(band .EQ. 1, "80 percent")

! Test 3: 81 percent needs five diagonals
CALL CSRGetBandPart(4, ia, dist, 81, band)
CALL OK(band .EQ. 2, "81 percent")

! Test 4: the outer diagonals are empty
CALL CSRGetBandPart(4, ia, dist, 100, band)
CALL OK(band .EQ. 2, "100 percent")

END PROGRAM main
