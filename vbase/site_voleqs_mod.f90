!=================================================!
!   Load default volume equations at site setup   !
!=================================================!
! Shared by the U.S. SITSET routines using NVEL methods 6 and 9
! and National Volume Biomass method 10. The eastern method 5/8
! defaults and Southern product codes and debug output stay in SITSET.
module SITE_VOLEQS_MOD
  implicit none
  private
  public :: SITE_VOLEQS

contains

  subroutine SITE_VOLEQS(VARIANT)
    use CONTRL_MOD, only: LFIANVB, METHB, METHC
    use NVB_REGION_CHECK_MOD, only: NVB_REGION_CHECK
    use NVBEQDEF_MOD, only: NVBEQDEF
    use PLOT_MOD, only: FIAJSP, JSP, KODFOR
    use VARCFG_MOD, only: CFG_MAXSP
    use VOLEQDEF_MOD, only: VOLEQDEF
    use VOLSTD_MOD, only: VEQNNC, VEQNNB
    implicit none

    character(len=2), intent(in) :: VARIANT
    character(len=2) :: VAR,FORST,DIST,PROD
    character(len=11) :: VOLEQ
    integer :: IREGN,INTFOR,ISPC,IFIASP,NVBSP,ERRFLAG
    logical :: CLEAR_NULL

    VAR = VARIANT
    IREGN = KODFOR/100
    INTFOR = KODFOR - IREGN*100
    write(FORST,'(I2)')INTFOR
    if (INTFOR.lt.10) FORST(1:1) = '0'
    DIST = '  '
    PROD = '  '

    select case (VARIANT)
    case ('AK')
       ! Keep Alaska's location-code formatting and preserve its forest remaps.
       if (INTFOR.ne.10) FORST(1:1) = '0'
       if (KODFOR.eq.713.or.KODFOR.eq.720.or.IREGN.eq.74) then
          IREGN = 10
          FORST = '04'
       else if (KODFOR.eq.703.or.IREGN.eq.81) then
          IREGN = 10
          FORST = '05'
       end if
    case ('NC')
       ! Use Shasta-Trinity (510) for Simpson Timber.
       if (IREGN.eq.8) then
          IREGN = 5
          FORST = '10'
       end if
    case ('OP','PN')
       ! Use Olympic (609) for the Quinault reservation.
       if (IREGN.eq.8) then
          IREGN = 6
          FORST = '09'
       end if
    case ('SO')
       ! FORKOD maps industry lands to 701 and Warm Springs to 799.
       select case (KODFOR)
       case (701)
          IREGN = 5
          FORST = '05'
       case (799)
          IREGN = 6
          FORST = '01'
       end select
    end select

    ! Some variants also normalized preloaded cubic-foot equation names.
    CLEAR_NULL = .false.
    select case (VARIANT)
    case ('BM','EC','EM','IE','KT','NC','OC','OP','PN','TT')
       CLEAR_NULL = .true.
    end select

    if (LFIANVB) call NVB_REGION_CHECK
    do ISPC = 1,CFG_MAXSP
       if (VARIANT.eq.'EC') then
          read(FIAJSP(ISPC),'(I3)')IFIASP
       else
          read(FIAJSP(ISPC),'(I4)')IFIASP
       end if

       VOLEQ = ' '
       if ((METHC(ISPC).eq.6.or.METHC(ISPC).eq.9).and.VEQNNC(ISPC).eq.' ') then
          call VOLEQDEF(VAR,IREGN,FORST,DIST,IFIASP,PROD,VOLEQ,ERRFLAG)
          VEQNNC(ISPC) = VOLEQ
       else if (METHC(ISPC).eq.10) then
          ! Alaska uses white spruce for Lutz spruce in both lookups.
          if (VARIANT.eq.'AK'.and.JSP(ISPC).eq.'LS') IFIASP = 94
          NVBSP = IFIASP
          ! Southern Oregon uses curlleaf mountain-mahogany for birchleaf
          ! mountain-mahogany in the cubic-foot lookup only.
          if (VARIANT.eq.'SO'.and.IFIASP.eq.478) NVBSP = 475
          call NVBEQDEF(NVBSP,VOLEQ)
          VEQNNC(ISPC) = VOLEQ
       end if
       if (CLEAR_NULL.and.VEQNNC(ISPC)(11:11).eq.char(0)) VEQNNC(ISPC)(11:11) = ' '

       if ((METHB(ISPC).eq.6.or.METHB(ISPC).eq.9).and.VEQNNB(ISPC).eq.' ') then
          VOLEQ = ' '
          call VOLEQDEF(VAR,IREGN,FORST,DIST,IFIASP,PROD,VOLEQ,ERRFLAG)
          VEQNNB(ISPC) = VOLEQ
       end if
    end do
  end subroutine SITE_VOLEQS

end module SITE_VOLEQS_MOD
