!=======================!
!   dispatch : bratio   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for BRATIO (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. The variant
! table binds the base equation. SP22 can supply a donor and its species
! map when the run is set up.
! Implementations: BRATIO_AK (AK); BRATIO_BM (BM); BRATIO_CA (CA, OC);
! BRATIO_CI (CI); BRATIO_CR (CR); BRATIO_EC (EC); BRATIO_KT (CS, KT, NE);
! BRATIO_LS (LS); BRATIO_NC (NC); BRATIO_ON (ON); BRATIO_PN (OP, PN);
! BRATIO_SN (SN); BRATIO_SO (SO); BRATIO_TT (TT); BRATIO_UT (UT); BRATIO_VBASE
! (BC, EM, IE); BRATIO_WC (WC); BRATIO_WS (WS). dispatch/bratio_ext.f90 keeps
! the legacy external symbols (BRATIO) for callers outside the model.
module BRATIO_MOD
  implicit none
  private

  public :: BRATIO, BRATIO_BIND, BRATIO_SET_OVERRIDE

  public :: BRATIO_IFACE

  abstract interface
    function BRATIO_IFACE(IS,D,H)
      implicit none
      integer :: IS
      real :: D
      real :: H
      real :: BRATIO_IFACE
    end function BRATIO_IFACE
  end interface

  type, public :: BARK_RATIO_OVERRIDE
    procedure(BRATIO_IFACE), pointer, nopass :: EQUATION => null()
    integer, allocatable :: SPECIES(:)
  end type BARK_RATIO_OVERRIDE

  procedure(BRATIO_IFACE), pointer :: BRATIO_IMPL => null()
  type(BARK_RATIO_OVERRIDE) :: ACTIVE_OVERRIDE

contains

  subroutine BRATIO_BIND(IMPL)
    procedure(BRATIO_IFACE) :: IMPL
    BRATIO_IMPL => IMPL
  end subroutine BRATIO_BIND

  subroutine BRATIO_SET_OVERRIDE(OVERRIDE)
    type(BARK_RATIO_OVERRIDE), intent(in) :: OVERRIDE

    ! A successful run setup replaces the entire override, including when
    ! its caller chooses a new run with the default component.
    ACTIVE_OVERRIDE = OVERRIDE
  end subroutine BRATIO_SET_OVERRIDE

  function BRATIO(IS,D,H)
    use, intrinsic :: iso_fortran_env, only: error_unit
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IS
    real :: D
    real :: H
    real :: BRATIO
    integer :: MAPPED
    if (.not.associated(BRATIO_IMPL)) call DISPATCH_UNBOUND('BRATIO')

    ! Zero is a legacy no-species sentinel. Leave that call with the base
    ! routine, which defines its own no-species behavior.
    if (associated(ACTIVE_OVERRIDE%EQUATION) .and. IS /= 0) then
       if (IS >= 1 .and. IS <= size(ACTIVE_OVERRIDE%SPECIES)) then
          MAPPED = ACTIVE_OVERRIDE%SPECIES(IS)
          if (MAPPED > 0) then
             BRATIO = ACTIVE_OVERRIDE%EQUATION(MAPPED,D,H)
             return
          end if
       end if
       write(error_unit,'(A,I0)') 'FVS bark-ratio override has no donor species for base index ',IS
       error stop 1
    end if
    BRATIO = BRATIO_IMPL(IS,D,H)
  end function BRATIO

end module BRATIO_MOD
