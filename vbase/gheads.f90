!====================!
!   vbase : gheads   !
!====================!
! VBASE $Id: gheads.f 2438 2018-07-05 16:54:21Z gedixon $
! External compatibility wrappers for GHEADS_MOD's GHEADS, FIAHEAD and
! VOLEQHEAD (MOD13c). They keep the legacy external symbols and argument types
! for API clients and any caller not yet using the module.

subroutine GHEADS(NPLT,MGMID,KOSTND,KOTREE,ITITLE)
  use GHEADS_MOD, only: GHEADS_CHECKED => GHEADS
  implicit none
  character(len=26) :: NPLT
  character(len=4) :: MGMID
  integer :: KOSTND
  integer :: KOTREE
  character(len=72) :: ITITLE
  call GHEADS_CHECKED(NPLT,MGMID,KOSTND,KOTREE,ITITLE)
  return
end subroutine GHEADS

subroutine FIAHEAD(KOSTND)
  use GHEADS_MOD, only: FIAHEAD_CHECKED => FIAHEAD
  implicit none
  integer :: KOSTND
  call FIAHEAD_CHECKED(KOSTND)
  return
end subroutine FIAHEAD

subroutine VOLEQHEAD(KOSTND)
  use GHEADS_MOD, only: VOLEQHEAD_CHECKED => VOLEQHEAD
  implicit none
  integer :: KOSTND
  call VOLEQHEAD_CHECKED(KOSTND)
  return
end subroutine VOLEQHEAD
