!==========================================!
!   Generate reproducible random numbers   !
!==========================================!
! BASE $Id$
! External compatibility wrappers for RANN_MOD's RANN group (MOD08a). They keep
! the legacy external symbols RANN, RANSED, RANNGET and RANNPUT and their
! argument types for API clients and any caller not yet using the module. Each
! forwards to the module procedure, which owns the RANCOM stream.
subroutine RANN(SEL)
  use RANN_MOD, only: RANN_CHECKED => RANN
  implicit none
  real    :: SEL
  call RANN_CHECKED(SEL)
  return
end subroutine RANN

subroutine RANSED(LSET,SEED)
  use RANN_MOD, only: RANSED_CHECKED => RANSED
  implicit none
  logical :: LSET
  real    :: SEED
  call RANSED_CHECKED(LSET,SEED)
  return
end subroutine RANSED

subroutine RANNGET(PASSS0)
  use RANN_MOD, only: RANNGET_CHECKED => RANNGET
  implicit none
  double precision :: PASSS0
  call RANNGET_CHECKED(PASSS0)
  return
end subroutine RANNGET

subroutine RANNPUT(PASSS0)
  use RANN_MOD, only: RANNPUT_CHECKED => RANNPUT
  implicit none
  double precision :: PASSS0
  call RANNPUT_CHECKED(PASSS0)
  return
end subroutine RANNPUT
