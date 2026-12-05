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
  use BRATIO_MOD, only: BARK_RATIO_OVERRIDE, BRATIO_SET_OVERRIDE
  use BRATIO_BM_MOD, only: BRATIO_BM
  use BRATIO_KT_MOD, only: BRATIO_KT_DONOR
  use HTDBH_MOD, only: HTDBH_OVERRIDE, HTDBH_SET_OVERRIDE
  use HTDBH_BM_MOD, only: HTDBH_BM
  use HTDBH_CA_MOD, only: HTDBH_CA
  use HTDBH_NC_MOD, only: HTDBH_NC
  use HTDBH_PN_MOD, only: HTDBH_PN
  use HTDBH_SO_MOD, only: HTDBH_SO
  use HTDBH_WC_MOD, only: HTDBH_WC
  use HTDBH_WS_MOD, only: HTDBH_WS
  use CWCALC_MOD, only: CWCALC_OVERRIDE, CWCALC_SET_OVERRIDE
  use CWCALC_VIE_MOD, only: CWCALC_VIE_EQUATION
  use CWCALC_LS_MOD, only: CWCALC_LS_CODE, ON_CROWN_WIDTH_CODES
  use FMVINIT_MOD, only: FMVINIT_OVERRIDE, FMVINIT_SET_OVERRIDE
  use FMSPECIES_MOD, only: FIRE_SPECIES_ROW
  use FMVINIT_AK_MOD, only: FMVINIT_AK_SPECIES
  use FMVINIT_BC_MOD, only: FMVINIT_BC_SPECIES
  use FMVINIT_BM_MOD, only: FMVINIT_BM_SPECIES
  use FMVINIT_CI_MOD, only: FMVINIT_CI_SPECIES
  use FMVINIT_CR_MOD, only: FMVINIT_CR_SPECIES
  use FMVINIT_EC_MOD, only: FMVINIT_EC_SPECIES
  use FMVINIT_EM_MOD, only: FMVINIT_EM_SPECIES
  use FMVINIT_IE_MOD, only: FMVINIT_IE_SPECIES
  use FMVINIT_KT_MOD, only: FMVINIT_KT_SPECIES
  use FMVINIT_NC_MOD, only: FMVINIT_NC_SPECIES
  use FMVINIT_TT_MOD, only: FMVINIT_TT_SPECIES
  use FMVINIT_UT_MOD, only: FMVINIT_UT_SPECIES
  use FMVINIT_WS_MOD, only: FMVINIT_WS_SPECIES
  implicit none
  private

  integer, parameter, public :: FVS_COMPONENT_CONFIG_ERROR = 8
  integer, parameter :: BARK_RATIO = 1, CROWN_WIDTH = 2, HEIGHT_DIAMETER = 3, FIRE = 7, SNAGS = 8
  character(len=*), parameter :: CONFIG_OPTION = '--component-config'
  character(len=16), parameter :: COMPONENTS(*) = [character(len=16) :: &
       &'bark-ratio', 'crown-width', 'height-diameter', 'crown', 'mortality', &
       &'establishment', 'fire', 'snags', 'diameter-growth', 'height-growth']

  ! Donors whose equation or table rows read only their arguments, so the
  ! mapped donor species gives the donor's own value (SP22 and SP23).
  character(len=*), parameter :: BARK_RATIO_DONORS = 'BM KT'
  character(len=*), parameter :: HEIGHT_DIAMETER_DONORS = 'BM CA NC PN SO WC WS'
  character(len=*), parameter :: CROWN_WIDTH_DONORS = 'AK BC BM CI CR EC EM IE KT OP PN TT UT WC CS LS NE ON SN'
  character(len=*), parameter :: TABLE_DONORS = 'AK BC BM CI CR EC EM IE KT NC TT UT WS'
  ! These bases bind the stub HTDBH or none: they dub heights with
  ! calibrated Wykoff equations and never call an inventory equation.
  character(len=*), parameter :: NO_HTDBH_BASES = 'BC CI CR EM IE KT TT UT'
  ! The fire tables of these bases feed the eastern fire model.
  character(len=*), parameter :: EASTERN_FIRE_BASES = 'CS LS NE ON SN'

  ! Forest codes accepted by FORKOD for the donors whose height-diameter
  ! equation selects coefficients by forest, with the forest index each
  ! code reaches after FORKOD's own remapping.
  integer, parameter :: BM_FORESTS(2,5) = reshape([604,1, 607,2, 614,3, 616,4, 619,4],[2,5])
  integer, parameter :: PN_FORESTS(2,6) = reshape([609,1, 612,2, 800,3, 708,4, 709,5, 712,6],[2,6])
  integer, parameter :: SO_FORESTS(2,11) = reshape([601,1, 602,2, 620,3, 505,4, 506,5, 509,6, 511,7, &
       &701,8, 514,4, 799,10, 702,8],[2,11])
  integer, parameter :: WC_FORESTS(2,11) = reshape([603,1, 605,2, 606,3, 610,4, 615,5, 618,6, 708,7, &
       &709,8, 710,9, 711,10, 613,2],[2,11])

  abstract interface
    subroutine SPECIES_ROW_IFACE(I,ROW)
      import :: FIRE_SPECIES_ROW
      implicit none
      integer, intent(in) :: I
      type(FIRE_SPECIES_ROW), intent(inout) :: ROW
    end subroutine SPECIES_ROW_IFACE
  end interface

  type :: COMPONENT_MAP
    type(SPECIES_MAPPING), allocatable :: ROW(:)
  end type COMPONENT_MAP

  ! The base controls the run's dimensions and native species order. A
  ! blank donor uses that base. An explicit donor equal to the base also
  ! uses its native indices. The crosswalk is prepared before run I/O.
  type, public :: COMPONENT_CONFIG
    character(len=2) :: BASE = '  '
    character(len=2) :: DONOR(size(COMPONENTS)) = '  '
    integer :: LOCATION(size(COMPONENTS)) = 0
    integer :: FOREST = 0
    type(COMPONENT_MAP) :: MAP(size(COMPONENTS))
    type(BARK_RATIO_OVERRIDE) :: BARK
    type(HTDBH_OVERRIDE) :: HTDBH
    type(CWCALC_OVERRIDE) :: CROWN_WIDTH
    type(FMVINIT_OVERRIDE) :: TABLES
  end type COMPONENT_CONFIG

  public :: IS_COMPONENT_CONFIG_OPTION, SET_COMPONENT_CONFIG_PATH, READ_COMPONENT_CONFIG, REPORT_COMPONENT_CONFIG
  public :: HAS_COMPONENT_OVERRIDE, INSTALL_COMPONENT_OVERRIDES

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

  logical function HAS_COMPONENT_OVERRIDE(CONFIG)
    type(COMPONENT_CONFIG), intent(in) :: CONFIG
    integer :: I

    HAS_COMPONENT_OVERRIDE = .false.
    do I = 1,size(COMPONENTS)
       if (allocated(CONFIG%MAP(I)%ROW)) HAS_COMPONENT_OVERRIDE = .true.
    end do
  end function HAS_COMPONENT_OVERRIDE

  subroutine INSTALL_COMPONENT_OVERRIDES(CONFIG)
    type(COMPONENT_CONFIG), intent(in) :: CONFIG

    ! Replace every override, so a setup without donors restores defaults.
    call BRATIO_SET_OVERRIDE(CONFIG%BARK)
    call HTDBH_SET_OVERRIDE(CONFIG%HTDBH)
    call CWCALC_SET_OVERRIDE(CONFIG%CROWN_WIDTH)
    call FMVINIT_SET_OVERRIDE(CONFIG%TABLES)
  end subroutine INSTALL_COMPONENT_OVERRIDES

  subroutine REPORT_COMPONENT_CONFIG(CONFIG)
    type(COMPONENT_CONFIG), intent(in) :: CONFIG
    character(len=2) :: SOURCE
    character(len=4) :: DONOR_ALPHA
    character(len=16) :: TITLE
    type(SPECIES_CATALOG) :: TARGET
    integer :: I,J,K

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
    do K = 1,size(COMPONENTS)
       if (.not.allocated(CONFIG%MAP(K)%ROW)) cycle
       SOURCE = CONFIG%DONOR(K)
       TARGET = GET_SPECIES_CATALOG(SOURCE)
       TITLE = COMPONENTS(K)
       do I = 1,len_trim(TITLE)
          if (TITLE(I:I) >= 'a' .and. TITLE(I:I) <= 'z') TITLE(I:I) = achar(iachar(TITLE(I:I))-32)
       end do
       if (CONFIG%LOCATION(K) /= 0) then
          write(output_unit,'(A,I0,A,I0,A)') trim(TITLE)//' LOCATION (donor '//SOURCE//' forest code ', &
               &CONFIG%LOCATION(K),', forest index ',CONFIG%FOREST,')'
       end if
       write(output_unit,'(A)') trim(TITLE)//' CROSSWALK (donor '//SOURCE//')'
       write(output_unit,'(A)') 'Base index,Base FVS code,Donor index,Donor FVS code,Method'
       do I = 1,size(CONFIG%MAP(K)%ROW)
          J = CONFIG%MAP(K)%ROW(I)%DONOR_INDEX
          DONOR_ALPHA = ' '
          if (J > 0) DONOR_ALPHA = TARGET%ALPHA(J)
          write(output_unit,'(*(g0))') I,',',trim(JSP(I)),',',J,',',trim(DONOR_ALPHA),',',trim(CONFIG%MAP(K)%ROW(I)%METHOD)
       end do
    end do
    write(output_unit,'(A)') 'END FVS COMPONENT CONFIGURATION'
    flush(output_unit)
  end subroutine REPORT_COMPONENT_CONFIG

  subroutine READ_COMPONENT_CONFIG(PATH,CONFIG,STATUS)
    character(len=*), intent(in) :: PATH
    type(COMPONENT_CONFIG), intent(out) :: CONFIG
    integer, intent(out) :: STATUS
    character(len=256) :: LINE, MESSAGE, KEY
    character(len=2) :: DONOR
    character(len=12) :: SURROGATES(CFG_MAXSP,size(COMPONENTS)), NAME
    integer :: UNIT, IOS, ROW, HASH, EQUALS, COMPONENT, I, SPECIES, SUFFIX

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
       KEY = adjustl(LINE(:EQUALS-1))

       ! COMPONENT-surrogate=BASE_INDEX:DONOR_CODE resolves one row of
       ! that component's crosswalk.
       SUFFIX = index(KEY,'-surrogate',back=.true.)
       if (SUFFIX > 1 .and. KEY(SUFFIX:) == '-surrogate') then
          COMPONENT = findloc(COMPONENTS,KEY(:SUFFIX-1),dim=1)
          if (COMPONENT == 0) then
             MESSAGE = 'unknown component '//KEY(:SUFFIX-1)
             exit
          end if
          MESSAGE = 'expected '//trim(KEY)//'=BASE_INDEX:DONOR_CODE or BASE_INDEX:DONOR_INDEX'
          if (.not.PARSE_SPECIES_SURROGATE(adjustl(LINE(EQUALS+1:)),SPECIES,NAME)) exit
          if (SPECIES < 1 .or. SPECIES > CFG_MAXSP) exit
          if (SURROGATES(SPECIES,COMPONENT) /= ' ') then
             MESSAGE = 'duplicate '//trim(COMPONENTS(COMPONENT))//' surrogate for base species'
             exit
          end if
          ! In a config file a numeric target is a donor index. '#' is
          ! reserved for comments, so add SP21's index prefix here.
          if (verify(trim(NAME),'0123456789') == 0) then
             if (len_trim(NAME) == len(NAME)) exit
             NAME = '#'//trim(NAME)
          end if
          SURROGATES(SPECIES,COMPONENT) = NAME
          cycle
       end if

       ! COMPONENT-location=CODE names the donor forest code.
       SUFFIX = index(KEY,'-location',back=.true.)
       if (SUFFIX > 1 .and. KEY(SUFFIX:) == '-location') then
          COMPONENT = findloc(COMPONENTS,KEY(:SUFFIX-1),dim=1)
          if (COMPONENT /= HEIGHT_DIAMETER) then
             MESSAGE = 'only height-diameter takes a donor location'
             exit
          end if
          if (CONFIG%LOCATION(COMPONENT) /= 0) then
             MESSAGE = 'duplicate '//trim(KEY)
             exit
          end if
          MESSAGE = 'expected '//trim(KEY)//'=FOREST_CODE'
          NAME = adjustl(LINE(EQUALS+1:))
          if (len_trim(NAME) == 0 .or. len_trim(NAME) > 4 .or. verify(trim(NAME),'0123456789') /= 0) exit
          read(NAME,*,iostat=IOS) CONFIG%LOCATION(COMPONENT)
          if (IOS /= 0 .or. CONFIG%LOCATION(COMPONENT) == 0) exit
          cycle
       end if

       COMPONENT = findloc(COMPONENTS,trim(KEY),dim=1)
       if (COMPONENT == 0) then
          MESSAGE = 'unknown component '//trim(KEY)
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
       if (DONOR /= CONFIG%BASE .and. len(QUALIFIED_DONORS(COMPONENT)) == 0) then
          MESSAGE = 'donor '//DONOR//' for '//trim(COMPONENTS(COMPONENT))// &
               &' requires a qualified component (SP22/SP23)'
          exit
       end if
       CONFIG%DONOR(COMPONENT) = DONOR
    end do
    close(UNIT)

    if (.not.is_iostat_end(IOS)) then
       write(error_unit,'(A,I0,2A)') 'FVS component configuration '//PATH//':',ROW,': ',trim(MESSAGE)
       return
    end if
    do COMPONENT = 1,size(COMPONENTS)
       call PREPARE_COMPONENT(PATH,COMPONENT,CONFIG,SURROGATES(:,COMPONENT),STATUS)
       if (STATUS /= 0) return
    end do
  end subroutine READ_COMPONENT_CONFIG

  function QUALIFIED_DONORS(COMPONENT) result(LIST)
    integer, intent(in) :: COMPONENT
    character(len=:), allocatable :: LIST

    select case (COMPONENT)
    case (BARK_RATIO)
       LIST = BARK_RATIO_DONORS
    case (HEIGHT_DIAMETER)
       LIST = HEIGHT_DIAMETER_DONORS
    case (CROWN_WIDTH)
       LIST = CROWN_WIDTH_DONORS
    case (FIRE,SNAGS)
       LIST = TABLE_DONORS
    case default
       LIST = ''
    end select
  end function QUALIFIED_DONORS

  logical function LISTED(CODE,LIST)
    character(len=*), intent(in) :: CODE,LIST

    LISTED = index(' '//LIST//' ',' '//CODE//' ') > 0
  end function LISTED

  subroutine PREPARE_COMPONENT(PATH,COMPONENT,CONFIG,SURROGATES,STATUS)
    character(len=*), intent(in) :: PATH,SURROGATES(:)
    integer, intent(in) :: COMPONENT
    type(COMPONENT_CONFIG), intent(inout) :: CONFIG
    integer, intent(out) :: STATUS
    character(len=2) :: DONOR
    character(len=:), allocatable :: NAME
    type(SPECIES_MAPPING), allocatable :: MAP(:)
    logical :: FOUND
    integer :: I,UNRESOLVED

    STATUS = FVS_COMPONENT_CONFIG_ERROR
    DONOR = CONFIG%DONOR(COMPONENT)
    NAME = trim(COMPONENTS(COMPONENT))
    if (DONOR == '  ' .or. DONOR == CONFIG%BASE) then
       if (any(SURROGATES /= ' ')) then
          write(error_unit,'(A)') 'FVS component configuration '//PATH//': '//NAME//' surrogates require a different donor.'
       else if (CONFIG%LOCATION(COMPONENT) /= 0) then
          write(error_unit,'(A)') 'FVS component configuration '//PATH//': a '//NAME//' location requires a different donor.'
       else
          STATUS = 0
       end if
       return
    end if

    if (.not.LISTED(DONOR,QUALIFIED_DONORS(COMPONENT))) then
       write(error_unit,'(A)') 'FVS component configuration '//PATH//': donor '//DONOR// &
            &' requires a qualified component. The '//NAME//' component accepts '//QUALIFIED_DONORS(COMPONENT)//'.'
       return
    end if
    if (COMPONENT == HEIGHT_DIAMETER .and. LISTED(CONFIG%BASE,NO_HTDBH_BASES)) then
       write(error_unit,'(A)') 'FVS component configuration '//PATH//': base '//CONFIG%BASE// &
            &' has no inventory height-diameter equation to replace.'
       return
    end if
    if ((COMPONENT == FIRE .or. COMPONENT == SNAGS) .and. LISTED(CONFIG%BASE,EASTERN_FIRE_BASES)) then
       write(error_unit,'(A)') 'FVS component configuration '//PATH//': '//NAME// &
            &' donors are qualified for western fire-model bases only.'
       return
    end if

    call BUILD_SPECIES_CROSSWALK(CONFIG%BASE,DONOR,MAP)
    UNRESOLVED = 0
    do I = 1,size(MAP)
       if (SURROGATES(I) /= ' ') then
          call APPLY_NAMED_SURROGATE(DONOR,SURROGATES(I),MAP(I),FOUND)
          if (.not.FOUND) then
             write(error_unit,'(A,I0,2A)') 'FVS component configuration '//PATH//': invalid '//NAME// &
                  &' surrogate for index ',I,' with donor ',DONOR
             return
          end if
       end if
       if (MAP(I)%DONOR_INDEX == 0 .and. MAP(I)%METHOD /= 'unused') UNRESOLVED = UNRESOLVED+1
    end do
    if (UNRESOLVED > 0) then
       write(error_unit,'(A,I0,A)') 'FVS component configuration '//PATH//': ',UNRESOLVED, &
            &' unresolved '//NAME//' species. Name a donor species for each index.'
       do I = 1,size(MAP)
          if (MAP(I)%DONOR_INDEX == 0 .and. MAP(I)%METHOD /= 'unused') then
             write(error_unit,'(I4,3A)') I,' ',trim(JSP(I)),' '//trim(MAP(I)%METHOD)
          end if
       end do
       return
    end if

    select case (COMPONENT)
    case (BARK_RATIO)
       call PREPARE_BARK_RATIO(DONOR,MAP,CONFIG%BARK)
    case (HEIGHT_DIAMETER)
       call PREPARE_HEIGHT_DIAMETER(PATH,DONOR,MAP,CONFIG,STATUS)
       if (STATUS /= 0) return
       STATUS = FVS_COMPONENT_CONFIG_ERROR
    case (CROWN_WIDTH)
       call PREPARE_CROWN_WIDTH(DONOR,MAP,CONFIG%CROWN_WIDTH)
    case (FIRE,SNAGS)
       call PREPARE_TABLES(PATH,COMPONENT,DONOR,MAP,CONFIG%TABLES,STATUS)
       if (STATUS /= 0) return
       STATUS = FVS_COMPONENT_CONFIG_ERROR
    end select
    CONFIG%MAP(COMPONENT)%ROW = MAP
    STATUS = 0
  end subroutine PREPARE_COMPONENT

  subroutine PREPARE_BARK_RATIO(DONOR,MAP,OVERRIDE)
    character(len=2), intent(in) :: DONOR
    type(SPECIES_MAPPING), intent(in) :: MAP(:)
    type(BARK_RATIO_OVERRIDE), intent(out) :: OVERRIDE

    ! Neither donor reads the base stand or needs its initializer to run.
    select case (DONOR)
    case ('BM')
       OVERRIDE%EQUATION => BRATIO_BM
    case ('KT')
       OVERRIDE%EQUATION => BRATIO_KT_DONOR
    end select
    OVERRIDE%SPECIES = MAP%DONOR_INDEX
  end subroutine PREPARE_BARK_RATIO

  subroutine PREPARE_HEIGHT_DIAMETER(PATH,DONOR,MAP,CONFIG,STATUS)
    character(len=*), intent(in) :: PATH
    character(len=2), intent(in) :: DONOR
    type(SPECIES_MAPPING), intent(in) :: MAP(:)
    type(COMPONENT_CONFIG), intent(inout) :: CONFIG
    integer, intent(out) :: STATUS
    integer :: CODE,I
    integer, allocatable :: FORESTS(:,:)

    STATUS = FVS_COMPONENT_CONFIG_ERROR
    CODE = CONFIG%LOCATION(HEIGHT_DIAMETER)
    select case (DONOR)
    case ('BM')
       CONFIG%HTDBH%EQUATION => HTDBH_BM
       FORESTS = BM_FORESTS
    case ('CA')
       CONFIG%HTDBH%EQUATION => HTDBH_CA
    case ('NC')
       CONFIG%HTDBH%EQUATION => HTDBH_NC
    case ('PN')
       CONFIG%HTDBH%EQUATION => HTDBH_PN
       FORESTS = PN_FORESTS
    case ('SO')
       CONFIG%HTDBH%EQUATION => HTDBH_SO
       FORESTS = SO_FORESTS
    case ('WC')
       CONFIG%HTDBH%EQUATION => HTDBH_WC
       FORESTS = WC_FORESTS
    case ('WS')
       CONFIG%HTDBH%EQUATION => HTDBH_WS
    end select

    ! CA, NC and WS use one equation set everywhere. The others select
    ! coefficients by forest, so the donor forest must be named.
    if (.not.allocated(FORESTS)) then
       if (CODE /= 0) then
          write(error_unit,'(A)') 'FVS component configuration '//PATH//': the '//DONOR// &
               &' height-diameter equations do not use a location.'
          return
       end if
    else
       I = findloc(FORESTS(1,:),CODE,dim=1)
       if (CODE == 0 .or. I == 0) then
          write(error_unit,'(A)') 'FVS component configuration '//PATH//': donor '//DONOR// &
               &' height-diameter requires height-diameter-location set to one of its forest codes:'
          write(error_unit,'(*(1X,I0))') FORESTS(1,:)
          return
       end if
       CONFIG%FOREST = FORESTS(2,I)
       CONFIG%HTDBH%FOREST = FORESTS(2,I)
    end if
    CONFIG%HTDBH%SPECIES = MAP%DONOR_INDEX
    STATUS = 0
  end subroutine PREPARE_HEIGHT_DIAMETER

  subroutine PREPARE_CROWN_WIDTH(DONOR,MAP,OVERRIDE)
    character(len=2), intent(in) :: DONOR
    type(SPECIES_MAPPING), intent(in) :: MAP(:)
    type(CWCALC_OVERRIDE), intent(out) :: OVERRIDE
    type(SPECIES_CATALOG) :: TARGET
    integer :: I,J

    ! The western library maps the donor's species index to an equation by
    ! the donor's code. The qualified western donors have no forest-index
    ! branch, so the stand's location codes are their only location input.
    ! The eastern library selects by the donor's 2-character species code.
    OVERRIDE%VARIANT = DONOR
    OVERRIDE%SPECIES = MAP%DONOR_INDEX
    select case (DONOR)
    case ('CS','LS','NE','ON','SN')
       OVERRIDE%BY_CODE => CWCALC_LS_CODE
       TARGET = GET_SPECIES_CATALOG(DONOR)
       allocate(OVERRIDE%CODE(size(MAP)))
       OVERRIDE%CODE = ' '
       do I = 1,size(MAP)
          J = MAP(I)%DONOR_INDEX
          if (J == 0) cycle
          if (DONOR == 'ON') then
             OVERRIDE%CODE(I) = ON_CROWN_WIDTH_CODES(J)
          else
             OVERRIDE%CODE(I) = TARGET%ALPHA(J)(1:2)
          end if
       end do
    case default
       OVERRIDE%BY_VARIANT => CWCALC_VIE_EQUATION
    end select
  end subroutine PREPARE_CROWN_WIDTH

  subroutine PREPARE_TABLES(PATH,COMPONENT,DONOR,MAP,OVERRIDE,STATUS)
    character(len=*), intent(in) :: PATH
    integer, intent(in) :: COMPONENT
    character(len=2), intent(in) :: DONOR
    type(SPECIES_MAPPING), intent(in) :: MAP(:)
    type(FMVINIT_OVERRIDE), intent(inout) :: OVERRIDE
    integer, intent(out) :: STATUS
    procedure(SPECIES_ROW_IFACE), pointer :: ROWS => null()
    type(FIRE_SPECIES_ROW), allocatable :: TABLE(:)
    type(FIRE_SPECIES_ROW) :: LOW,HIGH
    logical :: SAME
    integer :: I,J

    STATUS = FVS_COMPONENT_CONFIG_ERROR
    select case (DONOR)
    case ('AK')
       ROWS => FMVINIT_AK_SPECIES
    case ('BC')
       ROWS => FMVINIT_BC_SPECIES
    case ('BM')
       ROWS => FMVINIT_BM_SPECIES
    case ('CI')
       ROWS => FMVINIT_CI_SPECIES
    case ('CR')
       ROWS => FMVINIT_CR_SPECIES
    case ('EC')
       ROWS => FMVINIT_EC_SPECIES
    case ('EM')
       ROWS => FMVINIT_EM_SPECIES
    case ('IE')
       ROWS => FMVINIT_IE_SPECIES
    case ('KT')
       ROWS => FMVINIT_KT_SPECIES
    case ('NC')
       ROWS => FMVINIT_NC_SPECIES
    case ('TT')
       ROWS => FMVINIT_TT_SPECIES
    case ('UT')
       ROWS => FMVINIT_UT_SPECIES
    case ('WS')
       ROWS => FMVINIT_WS_SPECIES
    end select

    ! Compute each mapped donor row twice from different starting values.
    ! A field that the donor leaves unset would differ, and is refused.
    allocate(TABLE(size(MAP)))
    do I = 1,size(MAP)
       J = MAP(I)%DONOR_INDEX
       if (J == 0) cycle
       LOW = FILLED_ROW(-7777.0,-77,.false.)
       HIGH = FILLED_ROW(-8888.0,-88,.true.)
       call ROWS(J,LOW)
       call ROWS(J,HIGH)
       if (COMPONENT == FIRE) then
          SAME = LOW%V2T == HIGH%V2T .and. LOW%LEAFLF == HIGH%LEAFLF .and. all(LOW%TFALL == HIGH%TFALL) &
               &.and. LOW%DKRCLS == HIGH%DKRCLS .and. (LOW%LSW .eqv. HIGH%LSW)
       else
          SAME = LOW%ALLDWN == HIGH%ALLDWN .and. LOW%DECAYX == HIGH%DECAYX .and. LOW%FALLX == HIGH%FALLX &
               &.and. all(LOW%HTX == HIGH%HTX) .and. LOW%PSOFT == HIGH%PSOFT
       end if
       if (.not.SAME) then
          write(error_unit,'(A,I0)') 'FVS component configuration '//PATH//': donor '//DONOR// &
               &' does not set every '//trim(COMPONENTS(COMPONENT))//' field for its species ',J
          return
       end if
       TABLE(I) = LOW
    end do
    if (COMPONENT == FIRE) then
       OVERRIDE%FIRE = TABLE
       OVERRIDE%FIRE_USE = MAP%DONOR_INDEX > 0
    else
       OVERRIDE%SNAGS = TABLE
       OVERRIDE%SNAG_USE = MAP%DONOR_INDEX > 0
    end if
    STATUS = 0
  end subroutine PREPARE_TABLES

  pure function FILLED_ROW(VALUE,CLASS,FLAG) result(ROW)
    real, intent(in) :: VALUE
    integer, intent(in) :: CLASS
    logical, intent(in) :: FLAG
    type(FIRE_SPECIES_ROW) :: ROW

    ROW%V2T = VALUE
    ROW%LEAFLF = VALUE
    ROW%TFALL = VALUE
    ROW%DKRCLS = CLASS
    ROW%LSW = FLAG
    ROW%ALLDWN = VALUE
    ROW%DECAYX = VALUE
    ROW%FALLX = VALUE
    ROW%HTX = VALUE
    ROW%PSOFT = VALUE
  end function FILLED_ROW

end module COMPONENT_CONFIG_MOD
