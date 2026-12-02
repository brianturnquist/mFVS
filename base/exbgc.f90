!=============================================!
!   Provide biogeochemistry extension stubs   !
!=============================================!
! BASE $Id$
! External compatibility wrappers for EXBGC_MOD's EXBGC, BGCINT, BGCIN, BGCGO,
! BGCGRO and BGCFVS (MOD14). They keep the legacy external symbol and argument
! types for any caller not using the module.
subroutine EXBGC()
  use EXBGC_MOD, only: EXBGC_CHECKED => EXBGC
  implicit none
  call EXBGC_CHECKED()
  return
end subroutine EXBGC

subroutine BGCINT()
  use EXBGC_MOD, only: BGCINT_CHECKED => BGCINT
  implicit none
  call BGCINT_CHECKED()
  return
end subroutine BGCINT

subroutine BGCIN(KEYWRD,ARRAY,LNOTBK,LKECHO)
  use EXBGC_MOD, only: BGCIN_CHECKED => BGCIN
  implicit none
  character(len=8) :: KEYWRD
  real :: ARRAY(12)
  logical :: LNOTBK(12)
  logical :: LKECHO
  call BGCIN_CHECKED(KEYWRD,ARRAY,LNOTBK,LKECHO)
  return
end subroutine BGCIN

subroutine BGCGO(L)
  use EXBGC_MOD, only: BGCGO_CHECKED => BGCGO
  implicit none
  logical :: L
  call BGCGO_CHECKED(L)
  return
end subroutine BGCGO

subroutine BGCGRO(I1,I2)
  use EXBGC_MOD, only: BGCGRO_CHECKED => BGCGRO
  implicit none
  integer :: I1
  integer :: I2
  call BGCGRO_CHECKED(I1,I2)
  return
end subroutine BGCGRO

subroutine BGCFVS(I1)
  use EXBGC_MOD, only: BGCFVS_CHECKED => BGCFVS
  implicit none
  integer :: I1
  call BGCFVS_CHECKED(I1)
  return
end subroutine BGCFVS
