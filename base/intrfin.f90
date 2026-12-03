!====================!
!   base : intrfin   !
!====================!
! BASE $Id$
! External compatibility wrappers for INTRFIN_MOD's INTRFIN (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine INTRFIN(IPTKNT,ISCRN,DBSKODE,LKECHO,DEBUG)
  use INTRFIN_MOD, only: INTRFIN_CHECKED => INTRFIN
  implicit none
  integer :: IPTKNT
  integer :: ISCRN
  integer*4 :: DBSKODE
  logical :: LKECHO
  logical :: DEBUG
  call INTRFIN_CHECKED(IPTKNT,ISCRN,DBSKODE,LKECHO,DEBUG)
  return
end subroutine INTRFIN
