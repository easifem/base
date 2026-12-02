!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Voigt, stress, strain and stress rate names of GlobalData

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: StrainMeasureAlmansi
USE GlobalData, ONLY: StrainMeasureGreen
USE GlobalData, ONLY: StrainMeasureRateOfDeformation
USE GlobalData, ONLY: StrainMeasureSmall
USE GlobalData, ONLY: StressMeasureCauchy
USE GlobalData, ONLY: StressMeasureKirchhoff
USE GlobalData, ONLY: StressMeasureMandel
USE GlobalData, ONLY: StressMeasurePK1
USE GlobalData, ONLY: StressMeasurePK2
USE GlobalData, ONLY: StressRateGreenNaghdi
USE GlobalData, ONLY: StressRateJaumann
USE GlobalData, ONLY: StressRateNone
USE GlobalData, ONLY: StressRateTruesdell
USE GlobalData, ONLY: VoigtForm3D
USE GlobalData, ONLY: VoigtFormAxisymmetric
USE GlobalData, ONLY: VoigtFormPlaneStrain
USE GlobalData, ONLY: VoigtFormPlaneStrainFull
USE GlobalData, ONLY: VoigtFormPlaneStress
USE GlobalData, ONLY: VoigtFormPlaneStressFull
USE GlobalData, ONLY: VoigtFormUniaxialStrain
USE GlobalData, ONLY: VoigtFormUniaxialStrainFull
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: every Voigt form has its own number
BLOCK
  INTEGER(I4B) :: names(8)
  names = [VoigtForm3D, VoigtFormPlaneStrain, VoigtFormPlaneStress, &
           VoigtFormAxisymmetric, VoigtFormUniaxialStrain, &
           VoigtFormPlaneStrainFull, VoigtFormUniaxialStrainFull, &
           VoigtFormPlaneStressFull]
  CALL OK(ALL(names .EQ. [0, 1, 2, 3, 4, 5, 6, 7]), "Voigt forms")
END BLOCK

! Test 2: every stress measure has its own number
BLOCK
  INTEGER(I4B) :: names(5)
  names = [StressMeasureCauchy, StressMeasureKirchhoff, StressMeasurePK1, &
           StressMeasurePK2, StressMeasureMandel]
  CALL OK(ALL(names .EQ. [1, 2, 3, 4, 5]), "stress measures")
END BLOCK

! Test 3: every strain measure has its own number
BLOCK
  INTEGER(I4B) :: names(4)
  names = [StrainMeasureSmall, StrainMeasureGreen, StrainMeasureAlmansi, &
           StrainMeasureRateOfDeformation]
  CALL OK(ALL(names .EQ. [1, 2, 3, 4]), "strain measures")
END BLOCK

! Test 4: every stress rate has its own number
BLOCK
  INTEGER(I4B) :: names(4)
  names = [StressRateNone, StressRateJaumann, StressRateTruesdell, &
           StressRateGreenNaghdi]
  CALL OK(ALL(names .EQ. [0, 1, 2, 3]), "stress rates")
END BLOCK

END PROGRAM main
