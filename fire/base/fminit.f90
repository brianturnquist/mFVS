!========================!
!   fire/base : fminit   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrappers for FMINIT_MOD's FMINIT, FMATV, FMSATV and
! FMLNKD (SP11 + MOD14). They keep the legacy external symbol and argument
! types for any caller not using the module.
subroutine FMINIT()
  use FMINIT_MOD, only: FMINIT_CHECKED => FMINIT
  implicit none
  call FMINIT_CHECKED()
  return
end subroutine FMINIT

subroutine FMATV(LRET)
  use FMINIT_MOD, only: FMATV_CHECKED => FMATV
  implicit none
  logical :: LRET
  call FMATV_CHECKED(LRET)
  return
end subroutine FMATV

subroutine FMSATV(LRET)
  use FMINIT_MOD, only: FMSATV_CHECKED => FMSATV
  implicit none
  logical :: LRET
  call FMSATV_CHECKED(LRET)
  return
end subroutine FMSATV

subroutine FMLNKD(LRET)
  use FMINIT_MOD, only: FMLNKD_CHECKED => FMLNKD
  implicit none
  logical :: LRET
  call FMLNKD_CHECKED(LRET)
  return
end subroutine FMLNKD
