!============================!
!   pg : restart_state_mod   !
!============================!
! State that restart files did not hold before format 2 (FIX07). Each routine
! both writes (LPUT true) and reads (LPUT false), so the two directions always
! use the same fields in the same order.
module RESTART_STATE_MOD
  implicit none
  private
  public :: RESTART_STATE, RESTART_TEXT

  include 'PRGPRM.f90'

contains

  subroutine RESTART_STATE (LPUT,WK3,IPNT,ILIMIT)
    use VARCFG_MOD, only: CFG_MAXSP, CFG_MAXTRE, CFG_VARIANTCD
    use ARRAYS_MOD, only: ABIRTH, CULL, DBH, DECAYCD, DEFECT, DG, HT, HT2TD, HTG, ICR, IDTREE, &
         &IMC, ISP, ISPECL, ITRE, ITRUNC, KUTKOD, LBIRTH, NORMHT, PLTSIZ, PROB, WDLDSTEM, WK4
    use CONTRL_MOD, only: LPERM, IREC2, ITRN, JOCALB, JOSUM
    use CROWN_FAMILY_MOD, only: CRMULT, CRDLOW, CRDHI, ICRFLG
    use DMCOM_MOD, only: NEWMOD
    use BCPLOT_MOD, only: GMULT_C, REIN_C
    use ECON_MOD, only: JOSUME
    use ESHAP_MOD, only: ITRNRM
    use ESHOOT_MOD, only: ISHOOT, JSHAGE, ASBAR, ASTPAR, DSTUMP, PRBREM
    use ESWSBW_MOD, only: NBWHST, IBWHST
    use FFERT_BASE_MOD, only: IFFDAT, FFPRMS
    use OUTCOM_MOD, only: OAGBIOCUR, OMERBIOCUR, OCSAWBIOCUR, OFOLIBIO, OAGCARBCUR, OMERCARBCUR, &
         &OCSAWCARBCUR, OFOLICARB, OAGBIOREM, OMERBIOREM, OCSAWBIOREM, OFOLIBIOREM, OAGCARBREM, &
         &OMERCARBREM, OCSAWCARBREM, OFOLICARBREM
    use PDEN_MOD, only: PRDA, PTPAA
    use PLOT_MOD, only: IPTINV
    use TWIGCOM_MOD, only: EBAU
    use VARCOM_MOD, only: IBASP, XMAXPT
    implicit none

    ! Variables
    logical :: LPUT,LOGICS(2)
    integer :: IPNT,ILIMIT,INTS(6),N
    real    :: WK3(*),REALS(2)

    !     SCALARS. IBASP IS ONTARIO'S LAST BASAL AREA CLASS IN MORTS. IFFDAT AND
    !     FFPRMS DESCRIBE THE LAST FERTILIZER APPLICATION, AND NBWHST AND IBWHST
    !     THE BUDWORM OUTBREAKS GIVEN TO THE ESTABLISHMENT MODEL. LPERM IS ALASKA'S
    !     PERMAFROST SWITCH.

    if (LPUT) then
       INTS = [IBASP,IFFDAT,JOCALB,JOSUM,JOSUME,NBWHST]
       REALS = [ASBAR,ASTPAR]
       LOGICS = [LPERM,NEWMOD]
    end if
    call XI(INTS,6)
    call XR(REALS,2)
    call XL(LOGICS,2)
    if (.not.LPUT) then
       IBASP = INTS(1)
       IFFDAT = INTS(2)
       JOCALB = INTS(3)
       JOSUM = INTS(4)
       JOSUME = INTS(5)
       NBWHST = INTS(6)
       ASBAR = REALS(1)
       ASTPAR = REALS(2)
       LPERM = LOGICS(1)
       NEWMOD = LOGICS(2)
    end if
    call XR(FFPRMS,4)
    call XI(IBWHST,size(IBWHST))

    !     CRNMULT SETTINGS. AK KEEPS ITS OWN COPY, WHICH VARPUT SAVES.

    call XR(CRMULT,CFG_MAXSP)
    call XR(CRDLOW,CFG_MAXSP)
    call XR(CRDHI,CFG_MAXSP)
    call XI(ICRFLG,CFG_MAXSP)

    !     LIVE TREES. ALL OF HT2TD IS KEPT, BECAUSE NEW TREES WITHOUT VOLUME REPORT
    !     THE VALUE LEFT IN THEIR RECORD (BUG 127). WK4 HOLDS THE TREES CUT THIS
    !     CYCLE FOR THE EVENT MONITOR.

    call XL(LBIRTH,ITRN)
    call XR(HT2TD(1,1),CFG_MAXTRE)
    call XR(HT2TD(1,2),CFG_MAXTRE)
    call XR(WK4,CFG_MAXTRE)

    !     DEAD INVENTORY TREES, KEPT AT THE END OF THE ARRAYS UNTIL CYCLE 1.

    N = CFG_MAXTRE-IREC2+1
    if (N.gt.0) then
       call XI(DECAYCD(IREC2),N)
       call XI(DEFECT(IREC2),N)
       call XI(ICR(IREC2),N)
       call XI(IDTREE(IREC2),N)
       call XI(IMC(IREC2),N)
       call XI(ISP(IREC2),N)
       call XI(ISPECL(IREC2),N)
       call XI(ITRE(IREC2),N)
       call XI(ITRUNC(IREC2),N)
       call XI(KUTKOD(IREC2),N)
       call XI(NORMHT(IREC2),N)
       call XI(WDLDSTEM(IREC2),N)
       call XL(LBIRTH(IREC2),N)
       call XR(ABIRTH(IREC2),N)
       call XR(CULL(IREC2),N)
       call XR(DBH(IREC2),N)
       call XR(DG(IREC2),N)
       call XR(HT(IREC2),N)
       call XR(HTG(IREC2),N)
       call XR(PLTSIZ(IREC2),N)
       call XR(PROB(IREC2),N)
    end if

    !     STUMPS THAT HAVE NOT SPROUTED YET.

    N = min(ITRNRM,CFG_MAXTRE)
    call XI(ISHOOT,N)
    call XI(JSHAGE,N)
    call XR(DSTUMP,N)
    call XR(PRBREM,N)

    !     POINT DENSITIES, AND NE BASAL AREA BY DIAMETER CLASS.

    call XR(EBAU,size(EBAU))
    call XR(XMAXPT,IPTINV)
    call XR(PRDA,IPTINV)
    call XR(PTPAA,IPTINV)

    !     BIOMASS AND CARBON DISTRIBUTIONS.

    call XR(OAGBIOCUR,7)
    call XR(OMERBIOCUR,7)
    call XR(OCSAWBIOCUR,7)
    call XR(OFOLIBIO,7)
    call XR(OAGCARBCUR,7)
    call XR(OMERCARBCUR,7)
    call XR(OCSAWCARBCUR,7)
    call XR(OFOLICARB,7)
    call XR(OAGBIOREM,7)
    call XR(OMERBIOREM,7)
    call XR(OCSAWBIOREM,7)
    call XR(OFOLIBIOREM,7)
    call XR(OAGCARBREM,7)
    call XR(OMERCARBREM,7)
    call XR(OCSAWCARBREM,7)
    call XR(OFOLICARBREM,7)

    !     BRITISH COLUMBIA. MORCON SETS GMULT_C AND REIN_C ONCE FOR EACH STAND.

    if (CFG_VARIANTCD.eq.'BC') then
       call XR(GMULT_C,2*CFG_MAXSP)
       call XR(REIN_C,2*CFG_MAXSP)
       if (NEWMOD) call NISI_STATE
    end if
    return

  contains

    !     BC'S SPATIAL DWARF MISTLETOE MODEL. THE SHADING TABLES SHD1 AND SHDPTR
    !     ARE CONSTANT.

    subroutine NISI_STATE
      use DMCOM_MOD, only: BC, MAXBC, ACTIVE, DEAD_BC, CRTHRD, BPCNT, MXHT, MXTHRX, VOLUME, &
           &LDETAIL, NTDN, DCDN, ZPDN, DMDMR, DMRATE, DMRDMX, DMOPQM, DMOPAQ, DMOPQ2, DMLTRX, &
           &DMLTNP, DMKTUN, DMETUN, DMSTUN, DMITUN, DMFLWR, DMCAP, DMDETH, DMSURV, DMCLMP, &
           &DMALPH, DMBETA, DMRDFF, SF, NEWSPR, NEWINT, DMINF, DMINF_BC, SHADE, LIGHT, BRKPNT, &
           &PBRKPT, CRAREA, DSTNCE
      use DMRANN_MOD, only: DMS0, DMSS
      logical :: FLAGS(4)
      integer :: I,J,K
      real    :: SCALARS(7)

      !     WORDS OF A REMOVED BUFFER, KEPT SO THAT STOP_FORMAT DOES NOT CHANGE.

      real    :: UNUSED(2*BPCNT + CRTHRD*DEAD_BC + CRTHRD*ACTIVE*MAXBC)

      UNUSED = 0.0
      if (LPUT) then
         FLAGS = [LDETAIL,NTDN,DCDN,ZPDN]
         SCALARS = [DMOPQM,DMCLMP,DMALPH,DMBETA,DMSS,transfer(DMS0,[0.0])]
      end if
      call XL(FLAGS,4)
      call XR(SCALARS,7)
      if (.not.LPUT) then
         LDETAIL = FLAGS(1)
         NTDN = FLAGS(2)
         DCDN = FLAGS(3)
         ZPDN = FLAGS(4)
         DMOPQM = SCALARS(1)
         DMCLMP = SCALARS(2)
         DMALPH = SCALARS(3)
         DMBETA = SCALARS(4)
         DMSS = SCALARS(5)
         DMS0 = transfer(SCALARS(6:7),DMS0)
      end if

      do I = 1,MAXBC
         call XI1(BC(I)%Spp)
         call XR(BC(I)%Mort,ACTIVE)
         call XR(BC(I)%Suprs,ACTIVE)
         call XR(BC(I)%Yr,ACTIVE)
         call XR(BC(I)%HfLf,ACTIVE)
      end do

      call XI(DMDMR,size(DMDMR))
      call XI(DMRDFF,size(DMRDFF))
      call XR(SF,size(SF))
      call XR(SHADE,MXHT)
      call XR(LIGHT,MXHT)
      call XR(CRAREA,MXTHRX)
      call XR(DSTNCE,MXTHRX)
      call XR(UNUSED,size(UNUSED))

      call XR(DMOPAQ,CFG_MAXSP)
      call XR(DMOPQ2,CFG_MAXSP)
      do K = 1,4
         do J = 1,2
            do I = 1,2
               call XR(DMLTRX(1,I,J,K),CFG_MAXSP)
            end do
         end do
      end do
      call XI(DMLTNP(1,1),CFG_MAXSP)
      call XI(DMLTNP(1,2),CFG_MAXSP)
      call XI(DMKTUN,CFG_MAXSP)
      call XR(DMETUN,CFG_MAXSP)
      call XR(DMSTUN,CFG_MAXSP)
      call XR(DMITUN,CFG_MAXSP)
      call XI(DMFLWR,CFG_MAXSP)
      call XR(DMCAP,CFG_MAXSP)
      call XR(DMDETH,CFG_MAXSP)
      call XR(DMSURV,CFG_MAXSP)

      call XI(DMRATE,ITRN)
      do J = 1,VOLUME
         do I = 1,MXHT
            call XR(DMRDMX(1,I,J),ITRN)
         end do
      end do
      do I = 1,BPCNT
         call XR(BRKPNT(1,I),ITRN)
         call XR(PBRKPT(1,I),ITRN)
      end do
      do I = 1,CRTHRD
         call XR(NEWSPR(1,I),ITRN)
         call XR(NEWINT(1,I),ITRN)
         do J = 1,DEAD_BC
            call XR(DMINF(1,I,J),ITRN)
         end do
         do K = 1,MAXBC
            do J = 1,ACTIVE
               call XR(DMINF_BC(1,I,J,K),ITRN)
            end do
         end do
      end do
    end subroutine NISI_STATE

    !     TRANSFER N WORDS IN THE DIRECTION LPUT SELECTS.

    subroutine XR (VAR,N)
      use PUTGETSUBS_MOD, only: BFREAD, BFWRIT
      real    :: VAR(*)
      integer :: N
      if (LPUT) then
         call BFWRIT (WK3,IPNT,ILIMIT,VAR,N,2)
      else
         call BFREAD (WK3,IPNT,ILIMIT,VAR,N,2)
      end if
    end subroutine XR

    subroutine XI (VAR,N)
      use PUTGETSUBS_MOD, only: IFREAD, IFWRIT
      integer :: VAR(*)
      integer :: N
      if (LPUT) then
         call IFWRIT (WK3,IPNT,ILIMIT,VAR,N,2)
      else
         call IFREAD (WK3,IPNT,ILIMIT,VAR,N,2)
      end if
    end subroutine XI

    subroutine XI1 (VAR)
      integer :: VAR,ONE(1)
      ONE(1) = VAR
      call XI(ONE,1)
      VAR = ONE(1)
    end subroutine XI1

    subroutine XL (VAR,N)
      use PUTGETSUBS_MOD, only: LFREAD, LFWRIT
      logical :: VAR(*)
      integer :: N
      if (LPUT) then
         call LFWRIT (WK3,IPNT,ILIMIT,VAR,N,2)
      else
         call LFREAD (WK3,IPNT,ILIMIT,VAR,N,2)
      end if
    end subroutine XL

  end subroutine RESTART_STATE

  subroutine RESTART_TEXT (LPUT,CBUFF,IPNT,LNCBUF)
    use CLIMATE_MOD, only: LCLIMATE, ATTR_LABELS, CLIMATE_NAME, NATTRS
    use CONTRL_MOD, only: KWDFIL, JOSTND
    use ESHAP_MOD, only: JOREGT
    use GENRPT_MOD, only: GETFILE, SETFILE, SETNRPTS
    use PLOT_MOD, only: ECOREG, JSP
    use VARCFG_MOD, only: CFG_MAXSP
    use VARCOM_MOD, only: PCOM, PCOMX
    implicit none

    !     CHARACTER STATE, AND THE TEXT OF THE TWO REPORT FILES THAT ARE COPIED
    !     TO THE MAIN OUTPUT AT THE END OF A STAND. EVERY STAND KEEPS ITS OWN
    !     TEXT, SO THE STANDS THAT FOLLOW DO NOT SHARE OR DELETE IT.

    ! Variables
    logical :: LPUT,LOPEN
    integer :: IPNT,LNCBUF,I,IUNIT
    character(len=1) :: CBUFF(LNCBUF)

    call XC(PCOM)
    call XC(PCOMX)
    call XC(ECOREG)
    do I = 1,CFG_MAXSP
       call XC(JSP(I))
    end do
    if (LCLIMATE) then
       call XC(CLIMATE_NAME)
       do I = 1,NATTRS
          call XC(ATTR_LABELS(I))
       end do
    end if

    !     GENERAL REPORT FILE (GENRPT).

    call GETFILE(IUNIT,LOPEN)
    call REPORT(IUNIT,LOPEN,TRIM(KWDFIL)//'_genrpt.txt')
    if (LPUT) then
       if (LOPEN) close(unit = IUNIT,status = 'delete')
       LOPEN = .false.
       call SETNRPTS(0)
    end if
    call SETFILE(LOPEN)

    !     ESTABLISHMENT REPORT FILE. THE NEXT STAND WRITES TO IT FROM THE START.

    LOPEN = .false.
    if (LPUT .and. JOREGT.ne.JOSTND) inquire(unit = JOREGT,opened = LOPEN)
    call REPORT(JOREGT,LOPEN,TRIM(KWDFIL)//'_RegenRpt.txt')
    if (LPUT .and. LOPEN) then
       rewind JOREGT
       endfile JOREGT
       rewind JOREGT
    end if
    return

  contains

    !     STORE THE LINES OF AN OPEN REPORT, OR WRITE THEM TO A NEW FILE.
    !     A LINE ENDS WITH A LINE FEED AND THE REPORT WITH A NULL.

    subroutine REPORT (IUNIT,LOPEN,CNAME)
      integer :: IUNIT,IOS,J
      logical :: LOPEN,LCONN
      character(len=*) :: CNAME
      character(len=1) :: C
      character(len=1024) :: LINE

      C = 'N'
      if (LOPEN) C = 'Y'
      call XC(C)
      LOPEN = C.eq.'Y'
      if (.not.LOPEN) return
      if (LPUT) then
         endfile IUNIT
         rewind IUNIT
         do
            read (IUNIT,'(A)',iostat = IOS) LINE
            if (IOS.ne.0) exit
            call XC(LINE(:len_trim(LINE)))
            call XC(achar(10))
         end do
         call XC(achar(0))
      else
         inquire(unit = IUNIT,opened = LCONN)
         if (LCONN) close(unit = IUNIT)
         open (unit = IUNIT,file = CNAME,status = 'replace',iostat = IOS)
         LOPEN = IOS.eq.0
         if (.not.LOPEN) write (*,'('' OPEN FAILED FOR '',A)') CNAME
         LINE = ' '
         J = 0
         do
            call XC(C)
            call STOPPING(IOS)
            if (C.eq.achar(0) .or. IOS.ne.0) exit
            if (C.eq.achar(10)) then
               if (LOPEN) write (IUNIT,'(A)') LINE(:J)
               LINE = ' '
               J = 0
            else
               J = J+1
               LINE(J:J) = C
            end if
         end do
      end if
    end subroutine REPORT

    !     A NONZERO RETURN CODE MEANS THAT THE RESTART FILE ENDED EARLY.

    subroutine STOPPING (IRTNCD)
      use CMDLINE_MOD, only: fvsGetRtnCode
      integer :: IRTNCD
      call fvsGetRtnCode(IRTNCD)
    end subroutine STOPPING

    subroutine XC (TEXT)
      use PUTGETSUBS_MOD, only: CHREAD, CHWRIT
      character(len=*) :: TEXT
      character(len=1) :: C
      integer :: J
      do J = 1,len(TEXT)
         if (LPUT) then
            C = TEXT(J:J)
            call CHWRIT (CBUFF,IPNT,LNCBUF,C,2)
         else
            call CHREAD (CBUFF,IPNT,LNCBUF,TEXT(J:J),2)
         end if
      end do
    end subroutine XC

  end subroutine RESTART_TEXT

end module RESTART_STATE_MOD
