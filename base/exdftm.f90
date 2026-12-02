!==========================================!
!   Provide tussock moth extension stubs   !
!==========================================!
! BASE $Id$
! External compatibility wrappers for EXDFTM_MOD's EXDFTM, TMINIT, DFTMIN,
! TMDAM, TMOPS, TMCOUP, DFTMGO, TMBMAS, TMOUT and TMKEY (MOD14). They keep the
! legacy external symbol and argument types for any caller not using the
! module.
subroutine EXDFTM()
  use EXDFTM_MOD, only: EXDFTM_CHECKED => EXDFTM
  implicit none
  call EXDFTM_CHECKED()
  return
end subroutine EXDFTM

subroutine TMINIT()
  use EXDFTM_MOD, only: TMINIT_CHECKED => TMINIT
  implicit none
  call TMINIT_CHECKED()
  return
end subroutine TMINIT

subroutine DFTMIN(LKECHO)
  use EXDFTM_MOD, only: DFTMIN_CHECKED => DFTMIN
  implicit none
  logical :: LKECHO
  call DFTMIN_CHECKED(LKECHO)
  return
end subroutine DFTMIN

subroutine TMDAM(II,ICODES)
  use EXDFTM_MOD, only: TMDAM_CHECKED => TMDAM
  implicit none
  integer :: II
  integer :: ICODES(6)
  call TMDAM_CHECKED(II,ICODES)
  return
end subroutine TMDAM

subroutine TMOPS()
  use EXDFTM_MOD, only: TMOPS_CHECKED => TMOPS
  implicit none
  call TMOPS_CHECKED()
  return
end subroutine TMOPS

subroutine TMCOUP()
  use EXDFTM_MOD, only: TMCOUP_CHECKED => TMCOUP
  implicit none
  call TMCOUP_CHECKED()
  return
end subroutine TMCOUP

subroutine DFTMGO(L)
  use EXDFTM_MOD, only: DFTMGO_CHECKED => DFTMGO
  implicit none
  logical :: L
  call DFTMGO_CHECKED(L)
  return
end subroutine DFTMGO

subroutine TMBMAS()
  use EXDFTM_MOD, only: TMBMAS_CHECKED => TMBMAS
  implicit none
  call TMBMAS_CHECKED()
  return
end subroutine TMBMAS

subroutine TMOUT()
  use EXDFTM_MOD, only: TMOUT_CHECKED => TMOUT
  implicit none
  call TMOUT_CHECKED()
  return
end subroutine TMOUT

subroutine TMKEY(KEY,KEYWRD)
  use EXDFTM_MOD, only: TMKEY_CHECKED => TMKEY
  implicit none
  integer :: KEY
  character(len=8) :: KEYWRD
  call TMKEY_CHECKED(KEY,KEYWRD)
  return
end subroutine TMKEY
