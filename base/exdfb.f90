!================================================!
!   Provide Douglas fir beetle extension stubs   !
!================================================!
! BASE $Id$
! External compatibility wrappers for EXDFB_MOD's EXDFB, DFBINT, DFBIN, DFBDAM,
! DFBSCH, DFBDRV, DFBGO, DFBOUT, DFBINV, DFBWIN and DFBKEY (MOD14). They keep
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine EXDFB()
  use EXDFB_MOD, only: EXDFB_CHECKED => EXDFB
  implicit none
  call EXDFB_CHECKED()
  return
end subroutine EXDFB

subroutine DFBINT()
  use EXDFB_MOD, only: DFBINT_CHECKED => DFBINT
  implicit none
  call DFBINT_CHECKED()
  return
end subroutine DFBINT

subroutine DFBIN(KEYWRD,ARRAY,LNOTBK,LKECHO)
  use EXDFB_MOD, only: DFBIN_CHECKED => DFBIN
  implicit none
  character(len=8) :: KEYWRD
  real :: ARRAY(12)
  logical :: LNOTBK(12)
  logical :: LKECHO
  call DFBIN_CHECKED(KEYWRD,ARRAY,LNOTBK,LKECHO)
  return
end subroutine DFBIN

subroutine DFBDAM(II,ICODES)
  use EXDFB_MOD, only: DFBDAM_CHECKED => DFBDAM
  implicit none
  integer :: II
  integer :: ICODES(6)
  call DFBDAM_CHECKED(II,ICODES)
  return
end subroutine DFBDAM

subroutine DFBSCH()
  use EXDFB_MOD, only: DFBSCH_CHECKED => DFBSCH
  implicit none
  call DFBSCH_CHECKED()
  return
end subroutine DFBSCH

subroutine DFBDRV()
  use EXDFB_MOD, only: DFBDRV_CHECKED => DFBDRV
  implicit none
  call DFBDRV_CHECKED()
  return
end subroutine DFBDRV

subroutine DFBGO(L)
  use EXDFB_MOD, only: DFBGO_CHECKED => DFBGO
  implicit none
  logical :: L
  call DFBGO_CHECKED(L)
  return
end subroutine DFBGO

subroutine DFBOUT()
  use EXDFB_MOD, only: DFBOUT_CHECKED => DFBOUT
  implicit none
  call DFBOUT_CHECKED()
  return
end subroutine DFBOUT

subroutine DFBINV()
  use EXDFB_MOD, only: DFBINV_CHECKED => DFBINV
  implicit none
  call DFBINV_CHECKED()
  return
end subroutine DFBINV

subroutine DFBWIN(L)
  use EXDFB_MOD, only: DFBWIN_CHECKED => DFBWIN
  implicit none
  logical :: L
  call DFBWIN_CHECKED(L)
  return
end subroutine DFBWIN

subroutine DFBKEY(KEY,KEYWRD)
  use EXDFB_MOD, only: DFBKEY_CHECKED => DFBKEY
  implicit none
  integer :: KEY
  character(len=8) :: KEYWRD
  call DFBKEY_CHECKED(KEY,KEYWRD)
  return
end subroutine DFBKEY
