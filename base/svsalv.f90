!=================================!
!   Stand visualization: SVSALV   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVSALV_MOD's SVSALV (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVSALV(IYR,MINDBH,MAXDBH,MAXAGE,OKSOFT,PROP,PROPLV)
  use SVSALV_MOD, only: SVSALV_CHECKED => SVSALV
  implicit none
  integer :: IYR
  real :: MINDBH
  real :: MAXDBH
  real :: MAXAGE
  integer :: OKSOFT
  real :: PROP
  real :: PROPLV
  call SVSALV_CHECKED(IYR,MINDBH,MAXDBH,MAXAGE,OKSOFT,PROP,PROPLV)
  return
end subroutine SVSALV
