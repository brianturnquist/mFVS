!======================!
!   base : htcal_mod
!======================!
! Height-growth calibration controls and correction terms.
module HTCAL_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: LHCOR2, LHTCAL, IFINTH, IHTG, FINTH, HCOR2, HSIG

  ! Variables
  logical :: LHCOR2

  logical :: LHTCAL(MAXSP)

  integer :: IFINTH,IHTG

  real    :: FINTH

  real    :: HCOR2(MAXSP),HSIG(MAXSP)

  !  HEIGHT GROWTH CALIBRATION COMMON /HTCAL/

  !     FINTH = MEASURMENT PERIOD FOR SMALL TREE HEIGHT GROWTH.
  !     HCOR2 = USER SUPPLIED CORRECTION TERMS...TO CORRECT THE
  !             HEIGHT GROWTH MODELS PRIOR TO CALIBRATION.
  !     HSIG  = DUMMY...MAY BE USED FOR SIGMAS.
  !     IFINTH= INTEGER VERSION OF FINTH.
  !     IHTG  = THE HEIGHT GROWTH VERSION OF IDG.
  !     LHCOR2= TRUE IF HCOR2 IS TO BE USED TO MODIFY HEIGHT GROWTH
  !             MODELS. SET FALSE IN GRINIT.
  !     LHTCAL= TRUE IF HEIGHT GROWTH CALIBRATION IS TO BE DONE,
  !             SET TRUE IN GRINIT.
end module HTCAL_MOD
