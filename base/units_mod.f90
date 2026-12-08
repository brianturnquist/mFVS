!=================================!
!   Choose U.S. or metric units   !
!=================================!
! BC and ON read and print metric units. The model works in U.S. units.
module UNITS_MOD
  use VARCFG_MOD, only: CFG_LMETRICVAR
  implicit none
  private
  public :: IF_METRIC, UNIT_TEXT

contains

  ! X * FACTOR / DIVISOR in BC and ON, and X elsewhere.

  pure real function IF_METRIC(X,FACTOR,DIVISOR)
    real, intent(in) :: X,FACTOR
    real, intent(in), optional :: DIVISOR

    IF_METRIC = X
    if (.not.CFG_LMETRICVAR) return
    IF_METRIC = X * FACTOR
    if (present(DIVISOR)) IF_METRIC = IF_METRIC / DIVISOR
  end function IF_METRIC

  ! The text METRIC in BC and ON, and US elsewhere.

  pure function UNIT_TEXT(US,METRIC)
    character(len=*), intent(in) :: US,METRIC
    character(len=merge(len(METRIC),len(US),CFG_LMETRICVAR)) :: UNIT_TEXT

    if (CFG_LMETRICVAR) then
       UNIT_TEXT = METRIC
    else
       UNIT_TEXT = US
    end if
  end function UNIT_TEXT

end module UNITS_MOD
