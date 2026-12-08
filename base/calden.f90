!=======================!
!   base : calden_mod
!=======================!
! Inventory density by plot, set in ESFLTR.
module CALDEN_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: TPACRE, BAAINV, TPAAINV

  ! Variables
  real    :: TPACRE

  real    :: BAAINV(MAXPLT),TPAAINV(MAXPLT)

  !  DEFINITIONS OF VARIABLES IN 'CALDEN' COMMON BLOCK:

  !  TPACRE  -- INVENTORY TREES PER ACRE IN STAND, SET IN ESFLTR.F
  !  BAAINV  -- INVENTORY BASAL AREA PER ACRE PER PLOT >= REGNBK,
  !             SET IN ESFLTR.F
  !  TPAAINV -- INVENTORY TREES PER ACRE PER PLOT >= REGNBK,
  !             SET IN ESFLTR.F
end module CALDEN_MOD
