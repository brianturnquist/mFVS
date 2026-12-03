!====================================================!
!   Return native species and caller site-index ranges !
!====================================================!
! CI, SO, TT, UT, BM $Id$
! External compatibility wrappers for SITERANGE_MOD's SITERANGE (MOD13c). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.

subroutine SITERANGE(IWHO,IS,SILOW,SIHIGH)
  use SITERANGE_MOD, only: SITERANGE_CHECKED => SITERANGE
  implicit none
  integer :: IWHO
  integer :: IS
  real :: SILOW
  real :: SIHIGH
  call SITERANGE_CHECKED(IWHO,IS,SILOW,SIHIGH)
  return
end subroutine SITERANGE
