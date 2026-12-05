!====================================================!
!   Read and report the run's component configuration
!====================================================!
module COMPONENT_CONFIG_MOD
  use, intrinsic :: iso_fortran_env, only: error_unit, output_unit
  use VARCFG_MOD, only: CFG_VARIANTCD, CFG_MAXSP, NORMALIZE_VARIANT
  use VARIANT_DEFAULTS_MOD, only: KNOWN_VARIANT
  use PLOT_MOD, only: JSP, FIAJSP, PLNJSP
  use NATIVE_SPECIES_MOD, only: SPECIES_CATALOG, GET_SPECIES_CATALOG
  use SPECIES_CROSSWALK_MOD, only: SPECIES_MAPPING, BUILD_SPECIES_CROSSWALK, &
       &APPLY_NAMED_SURROGATE, PARSE_SPECIES_SURROGATE
  use BRATIO_MOD, only: BARK_RATIO_OVERRIDE
  use BRATIO_BM_MOD, only: BRATIO_BM
  use BRATIO_KT_MOD, only: BRATIO_KT_DONOR
  implicit none
  private

  integer, parameter, public :: FVS_COMPONENT_CONFIG_ERROR = 8
  integer, parameter :: BARK_RATIO = 1
  character(len=*), parameter :: CONFIG_OPTION = '--component-config'
  character(len=16), parameter :: COMPONENTS(*) = [character(len=16) :: &
       &'bark-ratio', 'crown-width', 'height-diameter', 'crown', 'mortality', &
       &'establishment', 'fire', 'snags', 'diameter-growth', 'height-growth']

  ! The base controls the run's dimensions and native species order. A
  ! blank donor uses that base. An explicit donor equal to the base also
  ! uses its native indices. The crosswalk is prepared before run I/O.
  type, public :: COMPONENT_CONFIG
    character(len=2) :: BASE = '  '
    character(len=2) :: DONOR(size(COMPONENTS)) = '  '
    type(BARK_RATIO_OVERRIDE) :: BARK
    type(SPECIES_MAPPING), allocatable :: BARK_MAP(:)
  end type COMPONENT_CONFIG

  public :: IS_COMPONENT_CONFIG_OPTION, SET_COMPONENT_CONFIG_PATH, READ_COMPONENT_CONFIG, REPORT_COMPONENT_CONFIG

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

  subroutine REPORT_COMPONENT_CONFIG(CONFIG)
    type(COMPONENT_CONFIG), intent(in) :: CONFIG
    character(len=2) :: SOURCE
    character(len=4) :: DONOR_ALPHA
    type(SPECIES_CATALOG) :: TARGET
    integer :: I,J

    write(output_unit,'(A)') 'FVS COMPONENT CONFIGURATION (default '//CONFIG%BASE//')'
    write(output_unit,'(A)') 'Component,Source variant,Selection,Species mapping'
    do I = 1,size(COMPONENTS)
       SOURCE = CONFIG%DONOR(I)
       if (SOURCE == '  ') then
          write(output_unit,'(A)') trim(COMPONENTS(I))//','//CONFIG%BASE//',default,native-identity'
       else if (SOURCE /= CONFIG%BASE) then
          write(output_unit,'(A)') trim(COMPONENTS(I))//','//SOURCE//',explicit,crosswalk'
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
    if (allocated(CONFIG%BARK_MAP)) then
       SOURCE = CONFIG%DONOR(BARK_RATIO)
       TARGET = GET_SPECIES_CATALOG(SOURCE)
       write(output_unit,'(A)') 'BARK-RATIO CROSSWALK (donor '//SOURCE//')'
       write(output_unit,'(A)') 'Base index,Base FVS code,Donor index,Donor FVS code,Method'
       do I = 1,size(CONFIG%BARK_MAP)
          J = CONFIG%BARK_MAP(I)%DONOR_INDEX
          DONOR_ALPHA = ' '
          if (J > 0) DONOR_ALPHA = TARGET%ALPHA(J)
          write(output_unit,'(*(g0))') I,',',trim(JSP(I)),',',J,',',trim(DONOR_ALPHA),',',trim(CONFIG%BARK_MAP(I)%METHOD)
       end do
    end if
    write(output_unit,'(A)') 'END FVS COMPONENT CONFIGURATION'
    flush(output_unit)
  end subroutine REPORT_COMPONENT_CONFIG

  subroutine READ_COMPONENT_CONFIG(PATH,CONFIG,STATUS)
    character(len=*), intent(in) :: PATH
    type(COMPONENT_CONFIG), intent(out) :: CONFIG
    integer, intent(out) :: STATUS
    character(len=256) :: LINE, MESSAGE
    character(len=2) :: DONOR
    character(len=12) :: SURROGATES(CFG_MAXSP), NAME
    integer :: UNIT, IOS, ROW, HASH, EQUALS, COMPONENT, I, SPECIES

    STATUS = FVS_COMPONENT_CONFIG_ERROR
    CONFIG%BASE = CFG_VARIANTCD
    SURROGATES = ' '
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
       if (adjustl(LINE(:EQUALS-1)) == 'bark-ratio-surrogate') then
          MESSAGE = 'expected bark-ratio-surrogate=BASE_INDEX:DONOR_CODE or BASE_INDEX:DONOR_INDEX'
          if (.not.PARSE_SPECIES_SURROGATE(adjustl(LINE(EQUALS+1:)),SPECIES,NAME)) exit
          if (SPECIES < 1 .or. SPECIES > CFG_MAXSP) exit
          if (SURROGATES(SPECIES) /= ' ') then
             MESSAGE = 'duplicate bark-ratio surrogate for base species'
             exit
          end if
          ! In a config file a numeric target is a donor index. '#' is
          ! reserved for comments, so add SP21's index prefix here.
          if (verify(trim(NAME),'0123456789') == 0) then
             if (len_trim(NAME) == len(NAME)) exit
             NAME = '#'//trim(NAME)
          end if
          SURROGATES(SPECIES) = NAME
          cycle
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
       if (DONOR /= CONFIG%BASE .and. COMPONENT /= BARK_RATIO) then
          MESSAGE = 'donor '//DONOR//' for '//trim(COMPONENTS(COMPONENT))// &
               &' requires a qualified component (SP22/SP23)'
          exit
       end if
       CONFIG%DONOR(COMPONENT) = DONOR
    end do
    close(UNIT)

    if (is_iostat_end(IOS)) then
       call PREPARE_BARK_OVERRIDE(PATH,CONFIG,SURROGATES,STATUS)
    else
       write(error_unit,'(A,I0,2A)') 'FVS component configuration '//PATH//':',ROW,': ',trim(MESSAGE)
    end if
  end subroutine READ_COMPONENT_CONFIG

  subroutine PREPARE_BARK_OVERRIDE(PATH,CONFIG,SURROGATES,STATUS)
    character(len=*), intent(in) :: PATH,SURROGATES(:)
    type(COMPONENT_CONFIG), intent(inout) :: CONFIG
    integer, intent(out) :: STATUS
    character(len=2) :: DONOR
    logical :: FOUND
    integer :: I,UNRESOLVED

    STATUS = FVS_COMPONENT_CONFIG_ERROR
    DONOR = CONFIG%DONOR(BARK_RATIO)
    if (DONOR == '  ' .or. DONOR == CONFIG%BASE) then
       if (any(SURROGATES /= ' ')) then
          write(error_unit,'(A)') 'FVS component configuration '//PATH//': bark-ratio surrogates require a different donor.'
       else
          STATUS = 0
       end if
       return
    end if

    ! Qualify these two donors against their native equations. Neither
    ! reads the base stand or needs the donor's initializer to run.
    select case (DONOR)
    case ('BM')
       CONFIG%BARK%EQUATION => BRATIO_BM
    case ('KT')
       CONFIG%BARK%EQUATION => BRATIO_KT_DONOR
    case default
       write(error_unit,'(A)') 'FVS component configuration '//PATH//': donor '//DONOR// &
            &' requires a qualified component. The bark-ratio pilot accepts BM and KT.'
       return
    end select

    call BUILD_SPECIES_CROSSWALK(CONFIG%BASE,DONOR,CONFIG%BARK_MAP)
    UNRESOLVED = 0
    do I = 1,size(CONFIG%BARK_MAP)
       if (SURROGATES(I) /= ' ') then
          call APPLY_NAMED_SURROGATE(DONOR,SURROGATES(I),CONFIG%BARK_MAP(I),FOUND)
          if (.not.FOUND) then
             write(error_unit,'(A,I0,2A)') 'FVS component configuration '//PATH//': invalid bark-ratio surrogate for index ', &
                  &I,' with donor ',DONOR
             return
          end if
       end if
       if (CONFIG%BARK_MAP(I)%DONOR_INDEX == 0 .and. CONFIG%BARK_MAP(I)%METHOD /= 'unused') UNRESOLVED = UNRESOLVED+1
    end do
    if (UNRESOLVED > 0) then
       write(error_unit,'(A,I0,A)') 'FVS component configuration '//PATH//': ',UNRESOLVED, &
            &' unresolved bark-ratio species. Name a donor species for each index.'
       do I = 1,size(CONFIG%BARK_MAP)
          if (CONFIG%BARK_MAP(I)%DONOR_INDEX == 0 .and. CONFIG%BARK_MAP(I)%METHOD /= 'unused') then
             write(error_unit,'(I4,3A)') I,' ',trim(JSP(I)),' '//trim(CONFIG%BARK_MAP(I)%METHOD)
          end if
       end do
       return
    end if

    ! Only the donor procedure and mapped indices are needed during a run.
    CONFIG%BARK%SPECIES = CONFIG%BARK_MAP%DONOR_INDEX
    STATUS = 0
  end subroutine PREPARE_BARK_OVERRIDE

end module COMPONENT_CONFIG_MOD
