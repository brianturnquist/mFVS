!=======================!
!   volume : voleqdef   !
!=======================!
  !== last modified  09-15-2016 reconciled Vol. Eq. No. output from FVS with Cruise software-RNH
! BC's copy of an older NVEL voleqdef.f90 (SP12): VOLEQDEF and its helpers
! have the suffix _BC so that BC can link NVEL, which defines the original
! names. BC's default equations differ from NVEL's. The BC entry in
! VARIANT_DEFAULTS_MOD binds VOLEQDEF_BC to the VOLEQDEF dispatcher when BC
! is selected. Only region 1 remains (DOR10): FORKOD_BC keeps BC's forest code
! at 0, so SITSET asks for region 0, which has no default equations, and
! VOLEQNUM asks for region 1.
module VOLEQDEF_BC_MOD
  private
  public :: VOLEQDEF_BC

contains

  subroutine VOLEQDEF_BC (VAR,REGN,FORST,DIST,SPEC,PROD,VOLEQ,ERRFLAG)

    !    SUBROUTINE WILL RETURN THE DEFAULT VOLUME EQUATION NUMBER
    !        SPEC = 3 DIGIT FIA SPECIES CODE
        !DEC$ ATTRIBUTES DLLEXPORT::VOLEQDEF

    ! Variables
    character(len=2) :: FORST
    character(len=2) :: PROD
    character(len=2) :: DIST
    character(len=2) :: VAR
    character(len=10) :: VOLEQ
    integer :: ERRFLAG,REGN,SPEC

    if (REGN .eq.1) call R1_EQN_BC(FORST,SPEC,VAR,VOLEQ,ERRFLAG)

    return
  end subroutine VOLEQDEF_BC

    !//////////////////////////////////////////////////////////////////
  subroutine R1_EQN_BC(FORST,SPEC,VAR,VOLEQ,ERRFLAG)
    !      SEARCH BY FIA SPECIES CODE
    ! Variables
    character(len=10) :: VOLEQ
    character(len=2) :: FORST
    character(len=2) :: VAR
    integer :: SPEC,ERRFLAG
    character(len=10) :: EQNUM(81)
    integer :: FIA(38),FIRST,HALF,LAST,DONE,FORNUM,I
    ! SPECIES
    ! Balsam fir,           White fir,           Grand fir,       Subalpine fir,   Western juniper,
    ! Rocky Mt Juniper,     Subalpine larch,     Western larch,   Engelmann spruce, White spruce,
    ! Blue spruce,          Whitebark pine,      Bristlecone pine,Pinyon Pine,      Lodgepole pine,
    ! Limber pine,          Western white pine,  Ponderosa pine,  Singleleaf pinyon,border pinyon,
    ! Douglas fir,          Pacific yew,         Western redcedar,Western hemlock,  Mountain hemlock,
    ! Other Softwoods,      Rocky Mountain maple,Paper birch,     curlleaf mtn-mahog,green ash,
    ! Cottonwood,           balsam poplar,       plains cottonwood,Quaking aspen,  black cottonwood,
    ! Narrowleaf cottonwood,Other hardwood,      Unknown

    data (FIA(I),I = 1,38)/ 12,   15,   17,   19,   64,&
         &66,   72,   73,   93,   94,&
         &96,  101,  102,  106,  108,&
         &113,  119,  122,  133,  134,&
         &202,  231,  242,  263,  264,&
         &299,  321,  375,  475,  544,&
         &740,  741,  745,  746,  747,&
         &749,  998,  999/

    data (EQNUM(I),I = 1,81)/&
         &'I00FW2W012','102DVEW017','I00FW2W017','I00FW2W019','102DVEW060',&
         &'102DVEW106','I00FW2W019','I00FW2W073','I00FW2W093','102DVEW090',&
         &'102DVEW090','I00FW2W119','102DVEW108','102DVEW106','I00FW2W108',&
         &'I00FW2W073','I00FW2W119','I00FW2W122','102DVEW106','102DVEW106',&
         &'I00FW2W202','616BEHW231','I00FW2W242','I00FW2W260','I00FW2W260',&
         &'I00FW2W260','200DVEW746','101DVEW375','400DVEW475','101DVEW740',&
         &'102DVEW740','101DVEW740','102DVEW740','102DVEW746','102DVEW740',&
         &'102DVEW740','200DVEW746','I00FW2W260','203FW2W122','102DVEW740',&
         &'101DVEW108','100JB2W202','101DVEW202','102DVEW202','100FW2W202',&
         &'103DVEW202','101DVEW017','100JB2W017','101DVEW060','100JB2W108',&
         &'104DVEW108','103DVEW108','102DVEW260','100JB2W122','104DVEW122',&
         &'102DVEW122','105DVEW122','106DVEW122','101DVEW122','102DVEW019',&
         &'101DVEW019','100JB2W073','102DVEW073','101DVEW073','101DVEW999',&
         &'101DVEW260','102DVEW101','I12FW2W012','I11FW2W012','I13FW2W012',&
         &'I14FW2W012','I21FW2W012','I22FW2W012','102DVEW070','101DVEW240',&
         &'102DVEW240','102DVEW119','101DVEW119','103DVEW122','100JB2W019',&
         &'101DVEW090'/

    !  SEARCH FOR VALID EQUATION NUMBER

    if (SPEC.eq.9999) then
       do I = 1,81
          if (VOLEQ.eq.EQNUM(I)) then

             !  FOUND VALID EQUATION NUMBER

             SPEC = 8888
             return
          end if
       end do
       if (VOLEQ(1:7).eq.'616BEHW') then

          !  FOUND VALID WESTSIDE EQUATION NUMBER

          SPEC = 8888
          return
       end if

       if (VOLEQ(1:7).eq.'632BEHW') then

          !  FOUND VALID EASTSIDE EQUATION NUMBER

          SPEC = 8888
          return
       end if

       if (VOLEQ(1:7).eq.'B00BEHW') then

          !  FOUND VALID BLM/BIA/INDUSTRY LANDS EQUATION NUMBER

          SPEC = 8888
          return
       end if
       return
    end if

    LAST = 38
    read(FORST,'(I2)')FORNUM
    DONE = 0

    if (SPEC.eq.122.and. FORNUM.eq.8) then
       VOLEQ = EQNUM(39)
    else if (SPEC.eq.101) then
       if ((VAR.eq.'EM').or.(VAR.eq.'em').or.&
            &(VAR.eq.'IE').or.(VAR.eq.'ie').or.&
            &(VAR.eq.'CI').or.(VAR.eq.'ci')) then
          VOLEQ = EQNUM(1)
       end if
    else if ((VAR.eq.'EM'.or.VAR.eq.'em').and.((SPEC.eq.745).or.&
         &(SPEC.eq.747).or.(SPEC.eq.749))) then
       VOLEQ = EQNUM(40)
    else
       FIRST = 1

       do 5, while (DONE.eq.0)
       HALF = (LAST - FIRST +1)/2 + FIRST
       if (FIA(HALF) .eq. SPEC) then
          DONE = HALF
       else if (FIRST .eq. LAST) then
          ERRFLAG = 1
          DONE = -1
       else if (FIA(HALF) .lt. SPEC) then
          FIRST = HALF
       else
          LAST = HALF - 1
       end if
       5 continue

       if (DONE .lt.0) then
          if (SPEC.lt.300) then
             !              Other Softwood
             VOLEQ = EQNUM(26)
          else
             !              Other Hardwood
             VOLEQ = EQNUM(36)
          end if
       else
          VOLEQ = EQNUM(DONE)
       end if
    end if

    return
  end subroutine R1_EQN_BC

end module VOLEQDEF_BC_MOD
