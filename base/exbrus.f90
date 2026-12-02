!==========================================!
!   Provide blister rust extension stubs   !
!==========================================!
! BASE $Id$
! External compatibility wrappers for EXBRUS_MOD's EXBRUS, BRCMPR, BRDAM,
! BRESTB, BRTREG, BRINIT, BRIN, BRSETP, BRPR, BRROUT, BRKEY, BRTDEL, BRSOR and
! BRTRIP (MOD14). They keep the legacy external symbol and argument types for
! any caller not using the module.
subroutine EXBRUS()
  use EXBRUS_MOD, only: EXBRUS_CHECKED => EXBRUS
  implicit none
  call EXBRUS_CHECKED()
  return
end subroutine EXBRUS

subroutine BRCMPR(NCLAS,PROB,IND,IND1)
  use EXBRUS_MOD, only: BRCMPR_CHECKED => BRCMPR
  implicit none
  integer :: NCLAS
  real :: PROB(*)
  integer :: IND(*)
  integer :: IND1(*)
  call BRCMPR_CHECKED(NCLAS,PROB,IND,IND1)
  return
end subroutine BRCMPR

subroutine BRDAM(I1,I3)
  use EXBRUS_MOD, only: BRDAM_CHECKED => BRDAM
  implicit none
  integer :: I1
  integer :: I3(6)
  call BRDAM_CHECKED(I1,I3)
  return
end subroutine BRDAM

subroutine BRESTB(TIME,I1,I2)
  use EXBRUS_MOD, only: BRESTB_CHECKED => BRESTB
  implicit none
  real :: TIME
  integer :: I1
  integer :: I2
  call BRESTB_CHECKED(TIME,I1,I2)
  return
end subroutine BRESTB

subroutine BRTREG()
  use EXBRUS_MOD, only: BRTREG_CHECKED => BRTREG
  implicit none
  call BRTREG_CHECKED()
  return
end subroutine BRTREG

subroutine BRINIT()
  use EXBRUS_MOD, only: BRINIT_CHECKED => BRINIT
  implicit none
  call BRINIT_CHECKED()
  return
end subroutine BRINIT

subroutine BRIN(KEYWRD,ARRAY,LNOTBK,LKECHO)
  use EXBRUS_MOD, only: BRIN_CHECKED => BRIN
  implicit none
  character(len=8) :: KEYWRD
  real :: ARRAY(12)
  logical :: LNOTBK(12)
  logical :: LKECHO
  call BRIN_CHECKED(KEYWRD,ARRAY,LNOTBK,LKECHO)
  return
end subroutine BRIN

subroutine BRSETP()
  use EXBRUS_MOD, only: BRSETP_CHECKED => BRSETP
  implicit none
  call BRSETP_CHECKED()
  return
end subroutine BRSETP

subroutine BRPR()
  use EXBRUS_MOD, only: BRPR_CHECKED => BRPR
  implicit none
  call BRPR_CHECKED()
  return
end subroutine BRPR

subroutine BRROUT()
  use EXBRUS_MOD, only: BRROUT_CHECKED => BRROUT
  implicit none
  call BRROUT_CHECKED()
  return
end subroutine BRROUT

subroutine BRKEY(KEY,KEYWRD)
  use EXBRUS_MOD, only: BRKEY_CHECKED => BRKEY
  implicit none
  integer :: KEY
  character(len=8) :: KEYWRD
  call BRKEY_CHECKED(KEY,KEYWRD)
  return
end subroutine BRKEY

subroutine BRTDEL(IVAC,IREC)
  use EXBRUS_MOD, only: BRTDEL_CHECKED => BRTDEL
  implicit none
  integer :: IVAC
  integer :: IREC
  call BRTDEL_CHECKED(IVAC,IREC)
  return
end subroutine BRTDEL

subroutine BRSOR()
  use EXBRUS_MOD, only: BRSOR_CHECKED => BRSOR
  implicit none
  call BRSOR_CHECKED()
  return
end subroutine BRSOR

subroutine BRTRIP(ITFN,I,WEIGHT)
  use EXBRUS_MOD, only: BRTRIP_CHECKED => BRTRIP
  implicit none
  integer :: ITFN
  integer :: I
  real :: WEIGHT
  call BRTRIP_CHECKED(ITFN,I,WEIGHT)
  return
end subroutine BRTRIP
