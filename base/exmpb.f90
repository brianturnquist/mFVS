!==================================================!
!   Provide mountain pine beetle extension stubs   !
!==================================================!
! BASE $Id$
! External compatibility wrappers for EXMPB_MOD's EXMPB, MPBINT, MPBIN, MPBDAM,
! MPBOPS, MPBCUP, MPBGO, MPBOUT, MPSDLP and MPKEY (MOD14). They keep the legacy
! external symbol and argument types for any caller not using the module.
subroutine EXMPB()
  use EXMPB_MOD, only: EXMPB_CHECKED => EXMPB
  implicit none
  call EXMPB_CHECKED()
  return
end subroutine EXMPB

subroutine MPBINT()
  use EXMPB_MOD, only: MPBINT_CHECKED => MPBINT
  implicit none
  call MPBINT_CHECKED()
  return
end subroutine MPBINT

subroutine MPBIN(KEYWRD,ARRAY,LNOTBK,LKECHO)
  use EXMPB_MOD, only: MPBIN_CHECKED => MPBIN
  implicit none
  character(len=8) :: KEYWRD
  real :: ARRAY(12)
  logical :: LNOTBK(12)
  logical :: LKECHO
  call MPBIN_CHECKED(KEYWRD,ARRAY,LNOTBK,LKECHO)
  return
end subroutine MPBIN

subroutine MPBDAM(II,ICODES)
  use EXMPB_MOD, only: MPBDAM_CHECKED => MPBDAM
  implicit none
  integer :: II
  integer :: ICODES(6)
  call MPBDAM_CHECKED(II,ICODES)
  return
end subroutine MPBDAM

subroutine MPBOPS()
  use EXMPB_MOD, only: MPBOPS_CHECKED => MPBOPS
  implicit none
  call MPBOPS_CHECKED()
  return
end subroutine MPBOPS

subroutine MPBCUP()
  use EXMPB_MOD, only: MPBCUP_CHECKED => MPBCUP
  implicit none
  call MPBCUP_CHECKED()
  return
end subroutine MPBCUP

subroutine MPBGO(L)
  use EXMPB_MOD, only: MPBGO_CHECKED => MPBGO
  implicit none
  logical :: L
  call MPBGO_CHECKED(L)
  return
end subroutine MPBGO

subroutine MPBOUT()
  use EXMPB_MOD, only: MPBOUT_CHECKED => MPBOUT
  implicit none
  call MPBOUT_CHECKED()
  return
end subroutine MPBOUT

subroutine MPSDLP()
  use EXMPB_MOD, only: MPSDLP_CHECKED => MPSDLP
  implicit none
  call MPSDLP_CHECKED()
  return
end subroutine MPSDLP

subroutine MPKEY(KEY,KEYWRD)
  use EXMPB_MOD, only: MPKEY_CHECKED => MPKEY
  implicit none
  integer :: KEY
  character(len=8) :: KEYWRD
  call MPKEY_CHECKED(KEY,KEYWRD)
  return
end subroutine MPKEY
