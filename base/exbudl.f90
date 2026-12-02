!=====================================!
!   Provide budworm extension stubs   !
!=====================================!
! BASE $Id$
! External compatibility wrappers for EXBUDL_MOD's EXBUDL, BWECUP, BWEGO,
! BWEINT, BWEIN, BWEOUT and BWEKEY (MOD14). They keep the legacy external
! symbol and argument types for any caller not using the module.
subroutine EXBUDL()
  use EXBUDL_MOD, only: EXBUDL_CHECKED => EXBUDL
  implicit none
  call EXBUDL_CHECKED()
  return
end subroutine EXBUDL

subroutine BWECUP()
  use EXBUDL_MOD, only: BWECUP_CHECKED => BWECUP
  implicit none
  call BWECUP_CHECKED()
  return
end subroutine BWECUP

subroutine BWEGO(L)
  use EXBUDL_MOD, only: BWEGO_CHECKED => BWEGO
  implicit none
  logical :: L
  call BWEGO_CHECKED(L)
  return
end subroutine BWEGO

subroutine BWEINT()
  use EXBUDL_MOD, only: BWEINT_CHECKED => BWEINT
  implicit none
  call BWEINT_CHECKED()
  return
end subroutine BWEINT

subroutine BWEIN(LKECHO)
  use EXBUDL_MOD, only: BWEIN_CHECKED => BWEIN
  implicit none
  logical :: LKECHO
  call BWEIN_CHECKED(LKECHO)
  return
end subroutine BWEIN

subroutine BWEOUT()
  use EXBUDL_MOD, only: BWEOUT_CHECKED => BWEOUT
  implicit none
  call BWEOUT_CHECKED()
  return
end subroutine BWEOUT

subroutine BWEKEY(KEY,KEYWRD)
  use EXBUDL_MOD, only: BWEKEY_CHECKED => BWEKEY
  implicit none
  integer :: KEY
  character(len=8) :: KEYWRD
  call BWEKEY_CHECKED(KEY,KEYWRD)
  return
end subroutine BWEKEY
