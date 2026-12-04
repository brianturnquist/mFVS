!=======================================!
!   Handle unused habitat type inputs   !
!=======================================!
! AK $Id$
! AK, CS, NE, ON implementation of HABTYP (MOD12 + SP10), renamed HABTYP_AK.
! Each of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/habtyp_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module HABTYP_AK_MOD
  implicit none
  private
  public :: HABTYP_AK

contains

  subroutine HABTYP_AK (KARD2,ARRAY2)
    use VARCOM_MOD, only: PCOM
    use CONTRL_MOD, only: LSTART, ICL5, JOSTND
    implicit none

    !  DUMMY HABITAT ROUTINE USED IN VARIANTS THAT DON'T USE
    !  HABITAT TYPE AS A VARIABLE IN GROWTH FUNCTIONS.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    character(len=10) :: KARD2

    integer :: ITYPE,KODTYP

    real    :: ARRAY2,RDANUW

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = ARRAY2

    KODTYP = 0
    ITYPE = 0
    ICL5 = 999
    KARD2 = 'UNKNOWN   '
    PCOM = 'UNKNOWN '
    if (LSTART)write(JOSTND,21)
    21 format(/,T12,'HABITAT TYPE IS NOT USED IN THIS VARIANT')
    return
  end subroutine HABTYP_AK

end module HABTYP_AK_MOD
