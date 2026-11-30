!=================================!
!   Stand visualization: SVRANN   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVRANN_MOD's SVRANN group (MOD08a). They
! keep the legacy external symbols SVRANN, SVRSED, SVRANNGET and SVRANNPUT and
! their argument types for API clients and any caller not yet using the module.
! Each forwards to the module procedure, which owns the SVRCOM stream.
subroutine SVRANN(SEL)
  use SVRANN_MOD, only: SVRANN_CHECKED => SVRANN
  implicit none
  real    :: SEL
  call SVRANN_CHECKED(SEL)
  return
end subroutine SVRANN

subroutine SVRSED(LSET,SEED)
  use SVRANN_MOD, only: SVRSED_CHECKED => SVRSED
  implicit none
  logical :: LSET
  real    :: SEED
  call SVRSED_CHECKED(LSET,SEED)
  return
end subroutine SVRSED

subroutine SVRANNGET(PASSS0)
  use SVRANN_MOD, only: SVRANNGET_CHECKED => SVRANNGET
  implicit none
  double precision :: PASSS0
  call SVRANNGET_CHECKED(PASSS0)
  return
end subroutine SVRANNGET

subroutine SVRANNPUT(PASSS0)
  use SVRANN_MOD, only: SVRANNPUT_CHECKED => SVRANNPUT
  implicit none
  double precision :: PASSS0
  call SVRANNPUT_CHECKED(PASSS0)
  return
end subroutine SVRANNPUT
