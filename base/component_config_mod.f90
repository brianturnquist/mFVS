!====================================================!
!   Read and report the run's component configuration
!====================================================!
module COMPONENT_CONFIG_MOD
  use, intrinsic :: iso_fortran_env, only: error_unit, output_unit
  use VARCFG_MOD, only: CFG_VARIANTCD, CFG_MAXSP, NORMALIZE_VARIANT
  use VARIANT_DEFAULTS_MOD, only: KNOWN_VARIANT
  use PLOT_MOD, only: JSP, FIAJSP, PLNJSP
  implicit none
  private

  integer, parameter, public :: FVS_COMPONENT_CONFIG_ERROR = 8
  character(len=*), parameter :: CONFIG_OPTION = '--component-config'
  character(len=16), parameter :: COMPONENTS(*) = [character(len=16) :: &
       &'bark-ratio', 'crown-width', 'height-diameter', 'crown', 'mortality', &
       &'establishment', 'fire', 'snags', 'diameter-growth', 'height-growth']

  ! The base controls the run's dimensions and native species order. A
  ! blank donor uses that base. An explicit donor equal to the base also
  ! uses its native indices. SP21 and SP22 will enable other donors.
  type :: COMPONENT_CONFIG
    character(len=2) :: BASE
    character(len=2) :: DONOR(size(COMPONENTS)) = '  '
  end type COMPONENT_CONFIG

  public :: IS_COMPONENT_CONFIG_OPTION, SET_COMPONENT_CONFIG_PATH, REPORT_COMPONENT_CONFIG

contains

  pure logical function IS_COMPONENT_CONFIG_OPTION(ARG)
    character(len=*), intent(in) :: ARG

    IS_COMPONENT_CONFIG_OPTION = ARG == CONFIG_OPTION .or. index(ARG,CONFIG_OPTION//'=') == 1
  end function IS_COMPONENT_CONFIG_OPTION

  subroutine SET_COMPONENT_CONFIG_PATH(ARG,PATH,STATUS)
    character(len=*), intent(in) :: ARG
    character(len=:), allocatable, intent(inout) :: PATH
    integer, intent(out) :: STATUS
    integer, parameter :: FIRST = len(CONFIG_OPTION)+2

    STATUS = FVS_COMPONENT_CONFIG_ERROR
    if (len_trim(ARG) < FIRST) then
       write(error_unit,'(A)') 'FVS requires --component-config=FILE.'
    else if (allocated(PATH)) then
       write(error_unit,'(A)') 'FVS accepts only one --component-config option.'
    else
       PATH = ARG(FIRST:len_trim(ARG))
       STATUS = 0
    end if
  end subroutine SET_COMPONENT_CONFIG_PATH

  subroutine REPORT_COMPONENT_CONFIG(PATH,STATUS)
    character(len=*), intent(in) :: PATH
    integer, intent(out) :: STATUS
    type(COMPONENT_CONFIG) :: CONFIG
    character(len=2) :: SOURCE
    integer :: I

    CONFIG%BASE = CFG_VARIANTCD
    call READ_COMPONENT_CONFIG(PATH,CONFIG,STATUS)
    if (STATUS /= 0) return

    write(output_unit,'(A)') 'FVS COMPONENT CONFIGURATION (default '//CONFIG%BASE//')'
    write(output_unit,'(A)') 'Component,Source variant,Selection,Species mapping'
    do I = 1,size(COMPONENTS)
       SOURCE = CONFIG%DONOR(I)
       if (SOURCE == '  ') then
          write(output_unit,'(A)') trim(COMPONENTS(I))//','//CONFIG%BASE//',default,native-identity'
       else
          write(output_unit,'(A)') trim(COMPONENTS(I))//','//SOURCE//',explicit,native-identity'
       end if
    end do
    ! Volume keeps its existing keyword/NVEL selection at stand initialization.
    write(output_unit,'(A)') 'volume,'//CONFIG%BASE//',keyword-selectable,native-identity'

    ! Print the identity mapping once for the components that use it. Use
    ! the initialized native codes and active extent, including other species.
    write(output_unit,'(A)') 'Default index,Source index,FVS code,FIA code,PLANTS code'
    do I = 1,CFG_MAXSP
       write(output_unit,'(I0,A,I0,6A)') I,',',I,',',trim(JSP(I)),',',trim(FIAJSP(I)),',',trim(PLNJSP(I))
    end do
    write(output_unit,'(A)') 'END FVS COMPONENT CONFIGURATION'
    flush(output_unit)
  end subroutine REPORT_COMPONENT_CONFIG

  subroutine READ_COMPONENT_CONFIG(PATH,CONFIG,STATUS)
    character(len=*), intent(in) :: PATH
    type(COMPONENT_CONFIG), intent(inout) :: CONFIG
    integer, intent(out) :: STATUS
    character(len=256) :: LINE, MESSAGE
    character(len=2) :: DONOR
    integer :: UNIT, IOS, ROW, HASH, EQUALS, COMPONENT, I

    STATUS = FVS_COMPONENT_CONFIG_ERROR
    open(newunit=UNIT,file=PATH,status='old',action='read',iostat=IOS,iomsg=MESSAGE)
    if (IOS /= 0) then
       write(error_unit,'(A)') 'FVS component configuration '//PATH//': '//trim(MESSAGE)
       return
    end if

    ROW = 0
    do
       ! A nonadvancing read detects an overlong record before it could
       ! truncate an assignment or hide a trailing token.
       read(UNIT,'(A)',advance='no',iostat=IOS,iomsg=MESSAGE) LINE
       if (is_iostat_end(IOS)) exit
       ROW = ROW+1
       if (IOS == 0) then
          MESSAGE = 'record exceeds 255 characters'
          exit
       end if
       if (.not.is_iostat_eor(IOS)) exit

       HASH = index(LINE,'#')
       if (HASH /= 0) LINE(HASH:) = ' '
       do I = 1,len_trim(LINE)
          if (LINE(I:I) == achar(9)) LINE(I:I) = ' '
       end do
       if (LINE == ' ') cycle

       EQUALS = index(LINE,'=')
       if (EQUALS <= 1) then
          MESSAGE = 'expected component=variant'
          exit
       end if
       COMPONENT = findloc(COMPONENTS,trim(adjustl(LINE(:EQUALS-1))),dim=1)
       if (COMPONENT == 0) then
          MESSAGE = 'unknown component '//trim(adjustl(LINE(:EQUALS-1)))
          exit
       end if
       if (CONFIG%DONOR(COMPONENT) /= '  ') then
          MESSAGE = 'duplicate component '//trim(COMPONENTS(COMPONENT))
          exit
       end if
       DONOR = NORMALIZE_VARIANT(adjustl(LINE(EQUALS+1:)))
       if (.not.KNOWN_VARIANT(DONOR)) then
          MESSAGE = 'expected a known two-letter donor variant'
          exit
       end if
       if (DONOR /= CONFIG%BASE) then
          MESSAGE = 'donor '//DONOR//' for '//trim(COMPONENTS(COMPONENT))// &
               &' requires species mapping (SP21) and a qualified component (SP22/SP23)'
          exit
       end if
       CONFIG%DONOR(COMPONENT) = DONOR
    end do
    close(UNIT)

    if (is_iostat_end(IOS)) then
       STATUS = 0
    else
       write(error_unit,'(A,I0,2A)') 'FVS component configuration '//PATH//':',ROW,': ',trim(MESSAGE)
    end if
  end subroutine READ_COMPONENT_CONFIG

end module COMPONENT_CONFIG_MOD
