!========================!
!   canada/bc : spctrn   !
!========================!
! CANADA-BC $Id$
! BC implementation of SPCTRN (MOD12 + SP10), renamed SPCTRN_BC. The BC
! BINDIMPL routine binds it to the dispatcher in dispatch/spctrn_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module SPCTRN_BC_MOD
  implicit none
  private
  public :: SPCTRN_BC, BC_SPECIES_ALIAS

contains

  subroutine SPCTRN_BC (SPCIN, ISPC1)
    implicit none

    !     PURPOSE:
    !     TAKES TREELIST FILE UPPER CASE SPECIES CODE AS INPUT AND RETURNS
    !     AN INTEGER INDEX TO THE SPECIES. NORMAL VALUES ARE IN THE 1-15
    !     RANGE; NON-MATCHES ARE ASSIGNED 14. THIS MESSY FORM IS SIMPLEST
    !     GIVEN THE WIDE VARIETY OF INPUT SPECIES CODES.

    character(len=*) :: SPCIN
    integer :: ISPC1

    ISPC1 = BC_SPECIES_ALIAS(SPCIN(:2))
    if (ISPC1 == 0) ISPC1 = 14
  end subroutine SPCTRN_BC

  pure integer function BC_SPECIES_ALIAS(SPCIN) result(ISPC1)
    character(len=2), intent(in) :: SPCIN

    ! Crosswalk callers may name a BC alias explicitly. Return zero for
    ! an unknown alias so only the legacy tree reader takes the fallback.
    select case (SPCIN)
    case ("PW")
       ISPC1 = 1
    case ("LW","L ")
       ISPC1 = 2
    case ("FD","F ")
       ISPC1 = 3
    case ("BG")
       ISPC1 = 4
    case ("HW","H ","HM")
       ISPC1 = 5
    case ("CW","C ")
       ISPC1 = 6
    case ("PL")
       ISPC1 = 7
    case ("SE","SX","S ","SW","SB","SS")
       ISPC1 = 8
    case ("BL","B ")
       ISPC1 = 9
    case ("PY")
       ISPC1 = 10
    case ("EP","E ")
       ISPC1 = 11
    case ("AT")
       ISPC1 = 12
    case ("AC")
       ISPC1 = 13
    case ("OC","Y ","YC","YP","BA","J ","JR","LA","LT","P ")
       ISPC1 = 14
    case ("PJ","PF","PX","PA","T ","TW","X ","XC","Z ","ZC")
       ISPC1 = 14
    case ("BB","BP","BM","BC","OA","OB","PM","PR","PS","SN")
       ISPC1 = 14
    case ("OT")
       ISPC1 = 14
    case ("OH","D ","DR","U ","UP","A ","AX","R ","RA","EA")
       ISPC1 = 15
    case ("EX","EW","K ","KC","V ","VB","VV","VP","G ","GP")
       ISPC1 = 15
    case ("M ","MB","MV","Q ","QG","W ","WB","WP","WA","WD")
       ISPC1 = 15
    case ("WS","WT","XH","ZH","UA","AD","EE","ES","VS","ME")
       ISPC1 = 15
    case ("MN","MS","OD","OE","OF","OG","QE")
       ISPC1 = 15
    case default
       ISPC1 = 0
    end select
  end function BC_SPECIES_ALIAS

end module SPCTRN_BC_MOD
