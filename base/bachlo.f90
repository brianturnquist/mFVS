!=============================================!
!   Draw normally distributed random values   !
!=============================================!
! BASE $Id$
! External compatibility wrapper for BACHLO_MOD's BACHLO (MOD08a). It keeps the
! legacy external function, its default REAL result and its procedure argument
! for API clients and any caller not yet using the module. A legacy caller's
! RANGEN is not checked; the module's callers are.
function BACHLO(XBAR,STDEV,RANGEN)
  use BACHLO_MOD, only: BACHLO_CHECKED => BACHLO, UNIFORM_DRAW
  implicit none
  real    :: STDEV,XBAR,BACHLO
  procedure(UNIFORM_DRAW) :: RANGEN
  BACHLO = BACHLO_CHECKED(XBAR,STDEV,RANGEN)
  return
end function BACHLO
