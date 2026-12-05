!=======================!
!   dispatch : cwcalc   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for CWCALC (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant table binds at selection, unless SP23
! run setup supplies a donor equation and species map.
! Implementations: CWCALC_LS (CS, LS, NE, ON, SN); CWCALC_VIE (AK, BC, BM, CA,
! CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS).
! dispatch/cwcalc_ext.f90 keeps the legacy external symbols (CWCALC) for
! callers outside the model.
module CWCALC_MOD
  implicit none
  private

  public :: CWCALC, CWCALC_BIND, CWCALC_SET_OVERRIDE

  public :: CWCALC_IFACE

  abstract interface
    subroutine CWCALC_IFACE(ISPC,P,D,H,CR,IICR,CW,IWHO,JOSTND)
      implicit none
      integer :: ISPC
      real :: P
      real :: D
      real :: H
      real :: CR
      integer :: IICR
      real :: CW
      integer :: IWHO
      integer :: JOSTND
    end subroutine CWCALC_IFACE
  end interface

  ! SP23 donor equations: the western library selects by variant code and
  ! that variant's species index; the eastern library by species code.
  abstract interface
    subroutine CWCALC_VARIANT_IFACE(VARACD,ISPC,P,D,H,CR,IICR,CW,IWHO,JOSTND)
      implicit none
      character(len=2), intent(in) :: VARACD
      integer :: ISPC
      real :: P
      real :: D
      real :: H
      real :: CR
      integer :: IICR
      real :: CW
      integer :: IWHO
      integer :: JOSTND
    end subroutine CWCALC_VARIANT_IFACE
    subroutine CWCALC_CODE_IFACE(SPCODE,P,D,H,CR,IICR,CW,IWHO,JOSTND)
      implicit none
      character(len=4), intent(in) :: SPCODE
      real :: P
      real :: D
      real :: H
      real :: CR
      integer :: IICR
      real :: CW
      integer :: IWHO
      integer :: JOSTND
    end subroutine CWCALC_CODE_IFACE
  end interface

  type, public :: CWCALC_OVERRIDE
    procedure(CWCALC_VARIANT_IFACE), pointer, nopass :: BY_VARIANT => null()
    procedure(CWCALC_CODE_IFACE), pointer, nopass :: BY_CODE => null()
    character(len=2) :: VARIANT = '  '
    integer, allocatable :: SPECIES(:)
    character(len=4), allocatable :: CODE(:)
  end type CWCALC_OVERRIDE

  procedure(CWCALC_IFACE), pointer :: CWCALC_IMPL => null()
  type(CWCALC_OVERRIDE) :: ACTIVE_OVERRIDE

contains

  subroutine CWCALC_BIND(IMPL)
    procedure(CWCALC_IFACE) :: IMPL
    CWCALC_IMPL => IMPL
  end subroutine CWCALC_BIND

  subroutine CWCALC_SET_OVERRIDE(OVERRIDE)
    type(CWCALC_OVERRIDE), intent(in) :: OVERRIDE

    ! A successful run setup replaces the entire override, including when
    ! its caller chooses a new run with the default component.
    ACTIVE_OVERRIDE = OVERRIDE
  end subroutine CWCALC_SET_OVERRIDE

  subroutine CWCALC(ISPC,P,D,H,CR,IICR,CW,IWHO,JOSTND)
    use, intrinsic :: iso_fortran_env, only: error_unit
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    real :: P
    real :: D
    real :: H
    real :: CR
    integer :: IICR
    real :: CW
    integer :: IWHO
    integer :: JOSTND
    integer :: MAPPED
    if (.not.associated(CWCALC_IMPL)) call DISPATCH_UNBOUND('CWCALC')

    if (allocated(ACTIVE_OVERRIDE%SPECIES)) then
       MAPPED = 0
       if (ISPC >= 1 .and. ISPC <= size(ACTIVE_OVERRIDE%SPECIES)) MAPPED = ACTIVE_OVERRIDE%SPECIES(ISPC)
       if (MAPPED <= 0) then
          write(error_unit,'(A,I0)') 'FVS crown-width override has no donor species for base index ',ISPC
          error stop 1
       end if
       if (associated(ACTIVE_OVERRIDE%BY_CODE)) then
          call ACTIVE_OVERRIDE%BY_CODE(ACTIVE_OVERRIDE%CODE(ISPC),P,D,H,CR,IICR,CW,IWHO,JOSTND)
       else
          call ACTIVE_OVERRIDE%BY_VARIANT(ACTIVE_OVERRIDE%VARIANT,MAPPED,P,D,H,CR,IICR,CW,IWHO,JOSTND)
       end if
       return
    end if
    call CWCALC_IMPL(ISPC,P,D,H,CR,IICR,CW,IWHO,JOSTND)
  end subroutine CWCALC

end module CWCALC_MOD
