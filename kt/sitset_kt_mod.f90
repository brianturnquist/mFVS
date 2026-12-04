!=====================================!
!   Initialize species site indices   !
!=====================================!
! KT $Id$
! KT implementation of SITSET (MOD12 + SP10), renamed SITSET_KT. The KT
! BINDIMPL routine binds it to the dispatcher in dispatch/sitset_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module SITSET_KT_MOD
  implicit none
  private
  public :: SITSET_KT

contains

  subroutine SITSET_KT
    use VARCFG_MOD, only: CFG_MAXSP
    use NVBEQDEF_MOD, only: NVBEQDEF
    use NVB_REGION_CHECK_MOD, only: NVB_REGION_CHECK
    use VOLEQDEF_MOD, only: VOLEQDEF
    use GHEADS_MOD, only: FIAHEAD, VOLEQHEAD
    use VOLSTD_MOD, only: VEQNNB, VEQNNC
    use PLOT_MOD, only: FIAJSP, NSP, IFOR, ITYPE, KODFOR, PMSDIU, SDIDEF
    use CONTRL_MOD, only: VARACD, LFIA, LFIANVB, JOSTND, METHB, METHC, BAMAX
    implicit none

    !  THIS SUBROUTINE IS USED TO SET SIMULATION CONTROLLING VALUES
    !  THAT HAVE NOT BEEN SET USING THE KEYWORDS --- SDIMAX, BAMAX.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: IFIASP,ERRFLAG
    character(len=2) :: FORST
    character(len=2) :: DIST
    character(len=2) :: PROD
    character(len=11) :: VOLEQ
    real    :: BAMAXA(30)
    integer :: I,ISPC,INTFOR,IREGN,J,JJ,K

    data BAMAXA/&
         &140.,220.,250.,310.,240.,270.,310.,310.,200.,310.,&
         &290.,330.,380.,440.,500.,500.,390.,390.,440.,180.,&
         &290.,400.,350.,390.,260.,300.,220.,220.,160.,300./

    !  SET SDIDEF AND BAMAX VALUES WHICH HAVE NOT BEEN SET BY KEYWORD.

    if (BAMAX.le.0) BAMAX = BAMAXA(ITYPE)
    do I = 1,CFG_MAXSP
       if (SDIDEF(I).le.0.) SDIDEF(I) = BAMAX/(0.5454154*(PMSDIU/100.))
       10 continue
    end do

    do I = 1,15
       J = (I-1)*10 + 1
       JJ = J+9
       if (JJ.gt.CFG_MAXSP)JJ = CFG_MAXSP
       write(JOSTND,90)(NSP(K,1)(1:2),K = J,JJ)
       90 format(/'SPECIES ',5X,10(A2,6X))
       write(JOSTND,91)(NINT(SDIDEF(K)),K = J,JJ )
       91 format('SDI MAX ',   10I8.0)
       if (JJ .eq. CFG_MAXSP)go to 93
       92 continue
    end do
    93 continue

    !  SET METHB & METHC DEFAULTS.  DEFAULTS ARE INITIALIZED TO 999 IN
    !  **GRINIT**.  IF THEY HAVE A DIFFERENT VALUE NOW, THEY WERE CHANGED
    !  BY KEYWORD IN INITRE. ONLY CHANGE THOSE NOT SET BY KEYWORD.

    !  COLVILLE  (IFOR=5) IS A REGION 6 FOREST. ALL OTHERS FORESTS IN THIS
    !  VARIANT ARE IN REGION 1.

    do ISPC = 1,CFG_MAXSP
       if (IFOR.eq.5) then
          if (METHB(ISPC).eq.999)METHB(ISPC) = 6
          if (METHC(ISPC).eq.999)METHC(ISPC) = 6
       else
          if (METHB(ISPC).eq.999)METHB(ISPC) = 6
          if (METHC(ISPC).eq.999)METHC(ISPC) = 6
       end if
       50 continue
    end do

    !  LOAD VOLUME EQUATION ARRAYS FOR ALL SPECIES

    INTFOR = KODFOR - (KODFOR/100)*100
    write(FORST,'(I2)')INTFOR
    if (INTFOR.lt.10)FORST(1:1) = '0'
    IREGN = KODFOR/100
    DIST = '  '
    PROD = '  '
    if (LFIANVB) call NVB_REGION_CHECK
    do ISPC = 1,CFG_MAXSP
       read(FIAJSP(ISPC),'(I4)')IFIASP
       VOLEQ = '           '
       if (((METHC(ISPC).eq.6).or.(METHC(ISPC).eq.9)).and.&
            &(VEQNNC(ISPC).eq.'           ')) then
          call VOLEQDEF(VARACD,IREGN,FORST,DIST,IFIASP,PROD,VOLEQ,ERRFLAG)
          VEQNNC(ISPC) = VOLEQ
       else if (METHC(ISPC).eq.10) then
          call NVBEQDEF(IFIASP, VOLEQ)
          VEQNNC(ISPC) = VOLEQ
       end if
       if (VEQNNC(ISPC)(11:11) .eq. CHAR(0)) VEQNNC(ISPC)(11:11) = " "
       if (((METHB(ISPC).eq.6).or.(METHB(ISPC).eq.9)).and.&
            &(VEQNNB(ISPC).eq.'           ')) then
          VOLEQ = '           '
          call VOLEQDEF(VARACD,IREGN,FORST,DIST,IFIASP,PROD,VOLEQ,ERRFLAG)
          VEQNNB(ISPC) = VOLEQ
       end if
    end do

    !  IF FIA CODES WERE IN INPUT DATA, WRITE TRANSLATION TABLE

    if (LFIA) then
       call FIAHEAD(JOSTND)
       write(JOSTND,211) (NSP(I,1)(1:2),FIAJSP(I),I = 1,CFG_MAXSP)
       211 format ((T12,8(A3,'=',A6,:,'; '),A,'=',A6))
    end if

    !  WRITE VOLUME EQUATION NUMBER TABLE

    call VOLEQHEAD(JOSTND)
    write(JOSTND,230)(NSP(J,1)(1:2),VEQNNC(J),VEQNNB(J),J = 1,CFG_MAXSP)
    230 format(4(2X,A2,4X,A11,1X,A10,1X))

    return
  end subroutine SITSET_KT

end module SITSET_KT_MOD
