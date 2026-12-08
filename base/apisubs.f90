!==================================================!
!   Checked implementations for the API bridges     !
!==================================================!
! BASE $Id$
module APISUBS_MOD
  use VARCFG_MOD, only: VARIANT_SELECTED, FVS_NO_VARIANT
  implicit none
  private

  public :: fvsTreeAttr, fvsSpeciesAttr, fvsEvmonAttr
  public :: fvsCloseFile, fvsSVSObjData, fvsFFEAttrs
  public :: fvsUnitConversion

  !     The external adapters keep the original calling conventions.
  !     Both the Fortran and C paths use the same implementations.
contains

  subroutine fvsTreeAttr(name,nch,action,ntrees,attr,rtnCode)
    use VARCFG_MOD, only: CFG_MAXTRE
    use FMCOM_MOD, only: CROWNW
    use VARCOM_MOD, only: PTBALT
    use ARRAYS_MOD, only: ABIRTH, BFV, CFV, CRWDTH, DBH, DEFECT, DG, HT, HTG, ICR, IDTREE, IMC, &
         &ISP, ISPECL, ITRE, KUTKOD, PCT, PLTSIZ, PROB, WK2, WK6, MCFV, SCFV
    use CONTRL_MOD, only: LSTART, IREC1, ITRN
    implicit none

    !     set and/or gets the named tree attributes
    !     name    = char string of the variable name, (case sensitive)
    !     nch     = the number of characters in "name"
    !     action  = char string that is one of "set" or "get" (case sensitive)
    !     ntrees  = the number of trees, length of attr
    !     attr    = a vector of length ntrees, always "double"
    !     rtnCode = 0 is OK, 1= "name" not found,
    !               2= ntrees is greater than maxtrees, not all data transfered
    !               3= there were more/fewer than ntrees.
    !               4= the length of the "name" string was too big or small

    ! Common blocks
    include "PRGPRM.f90"
    include "FMPARM.f90"


    ! Variables
    integer :: nch,rtnCode,ntrees,ntest
    real(kind = 8)      :: attr(ntrees)
    character(len=10) :: name
    character(len=4)  :: action

    if (.not.VARIANT_SELECTED()) then
       rtnCode = FVS_NO_VARIANT
       return
    end if

    name = name(1:nch)
    action = action(1:3)

    rtnCode = 0
    if (ntrees > CFG_MAXTRE) then
       attr = 0
       rtnCode = 2
       return
    end if

    if (LSTART) then
       ntest = IREC1
    else
       ntest = ITRN
    end if

    if (ntrees /= ntest) then
       attr = 0
       rtnCode = 3
       return
    end if

    select case(name)
    case ("tpa")
       if (action=="get") attr = prob(:ntrees)
       if (action=="set") prob(:ntrees) = real(attr,4)
    case ("mort")
       if (action=="get") attr = wk2(:ntrees)
       if (action=="set") wk2(:ntrees) = real(attr,4)
    case ("dbh")
       if (action=="get") attr = dbh(:ntrees)
       if (action=="set") dbh(:ntrees) = real(attr,4)
    case ("dg")
       if (action=="get") attr = dg(:ntrees)
       if (action=="set") dg(:ntrees) = real(attr,4)
    case ("ht")
       if (action=="get") attr = ht(:ntrees)
       if (action=="set") ht(:ntrees) = real(attr,4)
    case ("htg")
       if (action=="get") attr = htg(:ntrees)
       if (action=="set") htg(:ntrees) = real(attr,4)
    case ("crwdth")
       if (action=="get") attr = crwdth(:ntrees)
       if (action=="set") crwdth(:ntrees) = real(attr,4)
    case ("cratio")
       if (action=="get") attr = icr(:ntrees)
       if (action=="set") icr(:ntrees) = int(attr,4)
    case ("species")
       if (action=="get") attr = isp(:ntrees)
       if (action=="set") isp(:ntrees) = int(attr,4)
    case ("age")
       if (action=="get") attr = abirth(:ntrees)
       if (action=="set") abirth(:ntrees) = real(attr,4)
    case ("plot")
       if (action=="get") attr = itre(:ntrees)
       if (action=="set") itre(:ntrees) = int(attr,4)
    case ("tcuft")
       if (action=="get") attr = cfv(:ntrees)
       if (action=="set") cfv(:ntrees) = real(attr,4)
    case ("mcuft")
       if (action=="get") attr = mcfv(:ntrees)
       if (action=="set") mcfv(:ntrees) = real(attr,4)
    case ("scuft")
       if (action=="get") attr = scfv(:ntrees)
       if (action=="set") scfv(:ntrees) = real(attr,4)
    case ("bdft")
       if (action=="get") attr = bfv(:ntrees)
       if (action=="set") bfv(:ntrees) = real(attr,4)
    case ("defect")
       if (action=="get") attr = defect(:ntrees)
       if (action=="set") defect(:ntrees) = ifix(real(attr,4))
    case ("ptbalt")
       if (action=="get") attr = ptbalt(:ntrees)
       if (action=="set") ptbalt(:ntrees) = real(attr,4)
    case ("mgmtcd")
       if (action=="get") attr = imc(:ntrees)
       if (action=="set") imc(:ntrees) = int(attr,4)
    case ("plotsize")
       if (action=="get") attr = pltsiz(:ntrees)
       if (action=="set") pltsiz(:ntrees) = int(attr,4)
    case ("bapctile")
       if (action=="get") attr = pct(:ntrees)
       if (action=="set") pct(:ntrees) = int(attr,4)
    case ("crownwt0")
       if (action=="get") attr = crownw(:ntrees,0)
       if (action=="set") crownw(:ntrees,0) = real(attr,4)
    case ("crownwt1")
       if (action=="get") attr = crownw(:ntrees,1)
       if (action=="set") crownw(:ntrees,1) = real(attr,4)
    case ("crownwt2")
       if (action=="get") attr = crownw(:ntrees,2)
       if (action=="set") crownw(:ntrees,2) = real(attr,4)
    case ("crownwt3")
       if (action=="get") attr = crownw(:ntrees,3)
       if (action=="set") crownw(:ntrees,3) = real(attr,4)
    case ("crownwt4")
       if (action=="get") attr = crownw(:ntrees,4)
       if (action=="set") crownw(:ntrees,4) = real(attr,4)
    case ("crownwt5")
       if (action=="get") attr = crownw(:ntrees,5)
       if (action=="set") crownw(:ntrees,5) = real(attr,4)
    case ("id")
       if (action=="get") attr = idtree(:ntrees)
       if (action=="set") idtree(:ntrees) = int(attr,4)
    case ("special")
       if (action=="get") attr = ispecl(:ntrees)
       if (action=="set") ispecl(:ntrees) = int(attr,4)
    case ("kutkod")
       if (action=="get") attr = kutkod(:ntrees)
       if (action=="set") kutkod(:ntrees) = int(attr,4)
    case ("wk6")
       if (action=="get") attr = wk6(:ntrees)
       if (action=="set") wk6(:ntrees) = real(attr,4)
    case default
       rtnCode = 1
       attr = 0
    end select

    return
  end subroutine fvsTreeAttr

  subroutine fvsSpeciesAttr(name,nch,action,attr,rtnCode)
    use VARCFG_MOD, only: CFG_MAXSP
    use MULTCM_MOD, only: XDMULT, XHMULT, XMDIA1, XMDIA2, XMMULT, XRDMLT, XRHMLT
    use VOLSTD_MOD, only: BFMIND, BFSTMP, BFTOPD
    use PLOT_MOD, only: RELDSP, SDIDEF, SITEAR
    use CONTRL_MOD, only: LFIANVB, METHB, METHC, DBHMIN, FRMCLS, SIZCAP, STMP, TOPD, &
         &SCFMIND, SCFTOPD, SCFSTMP
    implicit none

    !     set and/or gets the named species attributes
    !     name    = char string of the variable name, (case sensitive)
    !     nch     = the number of characters in "name"
    !     action  = char string that is one of "set" or "get" (case sensitive)
    !     attr    = a vector of length data, always "double"
    !     rtnCode = 0 is OK, 1= "name" not found,
    !               2= not set; the cubic specs (mc*, scf*) are locked by
    !                  FIAVBC
    !               3= not set; method 10 (NSVB) can only be chosen with
    !                  the VOLUME/BFVOLUME keywords
    !               4= the length of the "name" string was too big or small

    !     the volume specs (bf*, mc*, scf*, frmcls) set here apply from the
    !     next volume calculation, so set them at a stop point before that
    !     cycle's volumes are computed. at stop point 7 they apply from the
    !     start of the run, like the VOLUME/BFVOLUME keywords, but they
    !     can't change which volume equation a species uses.

    ! Common blocks
    include "PRGPRM.f90"


    ! Variables
    integer :: nch,rtnCode
    integer :: iold(CFG_MAXSP),inew(CFG_MAXSP)
    real(kind = 8)      :: attr(CFG_MAXSP)
    character(len=10) :: name
    character(len=4)  :: action

    if (.not.VARIANT_SELECTED()) then
       rtnCode = FVS_NO_VARIANT
       return
    end if

    if (nch == 0 .or. nch > 10) then
       rtnCode = 4
       return
    end if

    name = name(1:nch)
    action = action(1:3)

    rtnCode = 0
    if (action=="set") then

       !       FIAVBC sets the cubic specs and blocks the VOLUME keyword, so
       !       the API can't change them either.

       select case(name)
       case ("mcmind","mctopd","mcstmp","mcmeth","scfmind","scftopd","scfstmp")
          if (LFIANVB) then
             rtnCode = 2
             return
          end if
       end select

       !       each species' volume equation is chosen from its method when
       !       the keywords are read (sitset), before any stop point. a switch
       !       to or from method 10 (NSVB) here would leave the old equation in
       !       place, so refuse it. other method changes, and setting 10 to 10,
       !       are allowed.

       if (name=="mcmeth" .or. name=="bfmeth") then
          if (name=="mcmeth") then
             iold = methc(1:CFG_MAXSP)
          else
             iold = methb(1:CFG_MAXSP)
          end if
          inew = int(attr,4)
          if (any(inew /= iold .and. (inew == 10 .or. iold == 10))) then
             rtnCode = 3
             return
          end if
       end if
    end if
    select case(name)
    case ("spccf")
       if (action=="get") attr = reldsp(1:CFG_MAXSP)
       if (action=="set") reldsp(1:CFG_MAXSP) = real(attr,4)
    case ("spsiteindx")
       if (action=="get") attr = sitear(1:CFG_MAXSP)
       if (action=="set") sitear(1:CFG_MAXSP) = real(attr,4)
    case ("spsdi")
       if (action=="get") attr = sdidef(1:CFG_MAXSP)
       if (action=="set") sdidef(1:CFG_MAXSP) = real(attr,4)

       !     volume calculation-related vectors

    case ("bfmind")
       if (action=="get") attr = bfmind(1:CFG_MAXSP)
       if (action=="set") bfmind(1:CFG_MAXSP) = real(attr,4)
    case ("bftopd")
       if (action=="get") attr = bftopd(1:CFG_MAXSP)
       if (action=="set") bftopd(1:CFG_MAXSP) = real(attr,4)
    case ("bfstmp")
       if (action=="get") attr = bfstmp(1:CFG_MAXSP)
       if (action=="set") bfstmp(1:CFG_MAXSP) = real(attr,4)
    case ("frmcls")
       if (action=="get") attr = frmcls(1:CFG_MAXSP)
       if (action=="set") frmcls(1:CFG_MAXSP) = real(attr,4)
    case ("bfmeth")
       if (action=="get") attr = methb(1:CFG_MAXSP)
       if (action=="set") methb(1:CFG_MAXSP) = int(attr,4)
    case ("mcmind")
       if (action=="get") attr = dbhmin(1:CFG_MAXSP)
       if (action=="set") dbhmin(1:CFG_MAXSP) = real(attr,4)
    case ("mctopd")
       if (action=="get") attr = topd(1:CFG_MAXSP)
       if (action=="set") topd(1:CFG_MAXSP) = real(attr,4)
    case ("mcstmp")
       if (action=="get") attr = stmp(1:CFG_MAXSP)
       if (action=="set") stmp(1:CFG_MAXSP) = real(attr,4)
    case ("mcmeth")
       if (action=="get") attr = methc(1:CFG_MAXSP)
       if (action=="set") methc(1:CFG_MAXSP) = int(attr,4)
    case ("scfmind")
       if (action=="get") attr = scfmind(1:CFG_MAXSP)
       if (action=="set") scfmind(1:CFG_MAXSP) = real(attr,4)
    case ("scftopd")
       if (action=="get") attr = scftopd(1:CFG_MAXSP)
       if (action=="set") scftopd(1:CFG_MAXSP) = real(attr,4)
    case ("scfstmp")
       if (action=="get") attr = scfstmp(1:CFG_MAXSP)
       if (action=="set") scfstmp(1:CFG_MAXSP) = real(attr,4)
    case ("baimult")
       if (action=="get") attr = xdmult(1:CFG_MAXSP)
       if (action=="set") xdmult(1:CFG_MAXSP) = real(attr,4)
    case ("htgmult")
       if (action=="get") attr = xhmult(1:CFG_MAXSP)
       if (action=="set") xhmult(1:CFG_MAXSP) = real(attr,4)
    case ("mortmult")
       if (action=="get") attr = xmmult(1:CFG_MAXSP)
       if (action=="set") xmmult(1:CFG_MAXSP) = real(attr,4)
    case ("mortdia1")
       if (action=="get") attr = xmdia1(1:CFG_MAXSP)
       if (action=="set") xmdia1(1:CFG_MAXSP) = real(attr,4)
    case ("mortdia2")
       if (action=="get") attr = xmdia2(1:CFG_MAXSP)
       if (action=="set") xmdia2(1:CFG_MAXSP) = real(attr,4)
    case ("regdmult")
       if (action=="get") attr = xrdmlt(1:CFG_MAXSP)
       if (action=="set") xrdmlt(1:CFG_MAXSP) = real(attr,4)
    case ("reghmult")
       if (action=="get") attr = xrhmlt(1:CFG_MAXSP)
       if (action=="set") xrhmlt(1:CFG_MAXSP) = real(attr,4)
       !     values from TREESZCP keyword
    case ("maxdbh")
       if (action=="get") attr = sizcap(:CFG_MAXSP,1)
       if (action=="set") sizcap(:CFG_MAXSP,1) = real(attr,4)
    case ("minmort")
       if (action=="get") attr = sizcap(:CFG_MAXSP,2)
       if (action=="set") sizcap(:CFG_MAXSP,2) = real(attr,4)
    case ("maxdbhcd")
       if (action=="get") attr = sizcap(:CFG_MAXSP,3)
       if (action=="set") sizcap(:CFG_MAXSP,3) = real(attr,4)
    case ("maxht")
       if (action=="get") attr = sizcap(:CFG_MAXSP,4)
       if (action=="set") sizcap(:CFG_MAXSP,4) = real(attr,4)

    case default
       rtnCode = 1
       attr = 0
    end select

    return
  end subroutine fvsSpeciesAttr

  subroutine fvsEvmonAttr(name,nch,action,attr,rtnCode)
    use UPCASE_MOD, only: UPCASE
    use FMCOM_MOD, only: FLIVE
    use OPCOM_MOD, only: MXTST5, CTSTV5, LTSTV4, LTSTV5, ITST5, TSTV1, TSTV2, TSTV3, TSTV4, &
         &TSTV5
    implicit none

    !     set and/or gets the named tree attributes
    !     name    = char string of the variable name, (case sensitive)
    !     nch     = the number of characters in "name"
    !     action  = char string that is one of "set" or "get" (case sensitive)
    !     attr    = a vector of length data, always "double"
    !     rtnCode = 0 is OK, 1=action is "get" and variable
    !               is known to be undefined. 2= "name" not found,

    ! Common blocks
    include "PRGPRM.f90"
    include "FMPARM.f90"


    ! Variables
    integer :: nch,rtncode,iv,i
    real(kind = 8)      :: attr
    character(len=9)  :: name
    character(len=4)  :: action
    character(len=8)  :: upname

    if (.not.VARIANT_SELECTED()) then
       rtnCode = FVS_NO_VARIANT
       return
    end if

    upname = ' '
    upname = name(1:nch)

    action = action(1:3)
    if (action=="get") attr = 0

    rtncode = 0
    select case(upname)
    case ("year")
       iv = 101
    case ("age")
       iv = 102
    case ("btpa")
       iv = 103
    case ("btcuft")
       iv = 104
    case ("bmcuft")
       iv = 105
    case ("bbdft")
       iv = 106
    case ("bba")
       iv = 107
    case ("bccf")
       iv = 108
    case ("btopht")
       iv = 109
    case ("badbh")
       iv = 110
    case ("yes")
       iv = 111
    case ("no")
       iv = 112
    case ("cycle")
       iv = 113
    case ("numtrees")
       iv = 114
    case ("bsdimax")
       iv = 115
    case ("bsdi")
       iv = 116
    case ("brden")
       iv = 117
    case ("brden2")
       iv = 118
    case ("bhtwtba")
       iv = 119
    case ("bscuft")
       iv = 120
    case ("habtype")
       iv = 126
    case ("slope")
       iv = 127
    case ("aspect")
       iv = 128
    case ("elev")
       iv = 129
    case ("sampwt")
       iv = 130
    case ("invyear")
       iv = 131
    case ("cendyear")
       iv = 132
    case ("evphase")
       iv = 133
    case ("smr")
       iv = 134
    case ("site")
       iv = 135
    case ("cut")
       iv = 136
    case ("lat")
       iv = 137
    case ("long")
       iv = 138
    case ("state")
       iv = 139
    case ("county")
       iv = 140
    case ("fortyp")
       iv = 141
    case ("sizcls")
       iv = 142
    case ("stkcls")
       iv = 143
    case ("propstk")
       iv = 144
    case ("mai")
       iv = 145
    case ("agecmp")
       iv = 146
    case ("bdbhwtba")
       iv = 147
    case ("silvahft")
       iv = 148
    case ("fisherin")
       iv = 149
    case ("bsdi2")
       iv = 150
    case ("babvbio")
       iv = 151
    case ("bmerbio")
       iv = 152
    case ("bsawbio")
       iv = 153
    case ("bfolbio")
       iv = 154
    case ("babvcrb")
       iv = 155
    case ("bmercrb")
       iv = 156
    case ("bsawcrb")
       iv = 157
    case ("bfolcrb")
       iv = 158
    case ("bgmd")
       iv = 159
    case ("loccode")
       iv = 160
    case ("atpa")
       iv = 201
    case ("atcuft")
       iv = 202
    case ("amcuft")
       iv = 203
    case ("abdft")
       iv = 204
    case ("aba")
       iv = 205
    case ("accf")
       iv = 206
    case ("atopht")
       iv = 207
    case ("aadbh")
       iv = 208
    case ("rtpa")
       iv = 209
    case ("rtcuft")
       iv = 210
    case ("rmcuft")
       iv = 211
    case ("rbdft")
       iv = 212
    case ("asdimax")
       iv = 213
    case ("asdi")
       iv = 214
    case ("arden")
       iv = 215
    case ("adbhwtba")
       iv = 216
    case ("arden2")
       iv = 217
    case ("asdi2")
       iv = 218
    case ("ahtwtba")
       iv = 219
    case ("ascuft")
       iv = 220
    case ("rscuft")
       iv = 221
    case ("aabvbio")
       iv = 222
    case ("rabvbio")
       iv = 223
    case ("amerbio")
       iv = 224
    case ("rmerbio")
       iv = 225
    case ("asawbio")
       iv = 226
    case ("rsawbio")
       iv = 227
    case ("aabvcrb")
       iv = 228
    case ("rabvcrb")
       iv = 229
    case ("amercrb")
       iv = 230
    case ("rmercrb")
       iv = 231
    case ("asawcrb")
       iv = 232
    case ("rsawcrb")
       iv = 233
    case ("afolbio")
       iv = 234
    case ("rfolbio")
       iv = 235
    case ("afolcrb")
       iv = 236
    case ("rfolcrb")
       iv = 237
    case ("agmd")
       iv = 237
    case ("acc")
       iv = 301
    case ("mort")
       iv = 302
    case ("pai")
       iv = 303
    case ("dtpa")
       iv = 305
    case ("dtpa%")
       iv = 306
    case ("dba")
       iv = 307
    case ("dba%")
       iv = 308
    case ("dccf")
       iv = 309
    case ("dccf%")
       iv = 310
    case ("tm%stnd")
       iv = 401
    case ("tm%df")
       iv = 402
    case ("tm%gf")
       iv = 403
    case ("mpbtpak")
       iv = 404
    case ("bw%stnd")
       iv = 405
    case ("mpbprob")
       iv = 406
    case ("bsclass")
       iv = 416
    case ("asclass")
       iv = 417
    case ("bstrdbh")
       iv = 418
    case ("astrdbh")
       iv = 419
    case ("fire")
       iv = 420
    case ("minsoil")
       iv = 421
    case ("crownidx")
       iv = 422
    case ("fireyear")
       iv = 423
    case ("bcancov")
       iv = 424
    case ("acancov")
       iv = 425
    case ("crbaseht")
       iv = 426
    case ("torchidx")
       iv = 427
    case ("crbulkdn")
       iv = 428
    case ("disccost")
       iv = 430
    case ("discrevn")
       iv = 431
    case ("forstval")
       iv = 432
    case ("harvcost")
       iv = 433
    case ("harvrevn")
       iv = 434
    case ("irr")
       iv = 435
    case ("pctcost")
       iv = 436
    case ("pnv")
       iv = 437
    case ("rprodval")
       iv = 438
    case ("sev")
       iv = 439
    case ("bmaxhs")
       iv = 440
    case ("amaxhs")
       iv = 441
    case ("bminhs")
       iv = 442
    case ("aminhs")
       iv = 443
    case ("bnumss")
       iv = 444
    case ("anumss")
       iv = 445
    case ("discrate")
       iv = 446
    case ("undiscst")
       iv = 447
    case ("undisrvn")
       iv = 448
    case ("eccuft")
       iv = 449
    case ("ecbdft")
       iv = 450
    case ("shrubwt")
       if (action=="get") attr = flive(1)
       if (action=="set") flive(1) = real(attr,4)
       return
    case ("herbwt")
       if (action=="get") attr = flive(2)
       if (action=="set") flive(2) = real(attr,4)
       return
    case default
       iv = 0
    end select

    if (iv == 0) then
       do i = 1,nch
          call upcase(upname(i:i))
       end do
       do i = 1,ITST5
          if (ctstv5(i).eq.upname) then
             if (action=="get") then
                if (LTSTV5(i)) then
                   attr = tstv5(i)
                else
                   rtncode = 1
                end if
             else if (action=="set") then
                tstv5(i) = real(attr,4)
                LTSTV5(i) = .true.
             else
                rtncode = 1
             end if
             return
          end if
       end do
       if (action=="set" .and. ITST5.lt.MXTST5) then
          ITST5 = ITST5+1
          LTSTV5(ITST5) = .true.
          tstv5(ITST5) = real(attr,4)
          ctstv5(ITST5) = upname
       else
          rtnCode = 1
       end if
       return
    end if

    i = mod(iv,100)
    iv = iv/100

    select case (iv)
    case (1)
       if (action=="get") attr = tstv1(i)
       if (action=="set") tstv1(i) = real(attr,4)
    case (2)
       if (action=="get") attr = tstv2(i)
       if (action=="set") tstv2(i) = real(attr,4)
    case (3)
       if (action=="get") attr = tstv3(i)
       if (action=="set") tstv3(i) = real(attr,4)
    case (4)
       if (action=="get") then
          if (ltstv4(i)) then
             attr = tstv4(i)
          else
             rtncode = 1
          end if
       end if
       if (action=="set") then
          tstv4(i) = real(attr,4)
          ltstv4(i) = .true.
       end if
    end select
    return
  end subroutine fvsEvmonAttr

  subroutine fvsCloseFile(filename,nch)
    implicit none


    !     this routine closes "filename" if it is opened, it is not called
    !     from within FVS. nch is the length of filename.

    ! Variables
    integer :: nch,i
    character(len=nch) :: filename
    logical :: ls
    if (nch <= 0) return
    inquire(file = filename(:nch),opened = ls)
    if (ls) then
       inquire(file = filename(:nch),number = i)
       if (i > 0) close(unit = i)
    end if
    return
  end subroutine fvsCloseFile

  subroutine fvsSVSObjData(name,nch,action,nobjs,attr,rtnCode)
    use SVS_STATE_MOD, only: MXSVOB, NSVOBJ, IOBJTP, IS2F, XSLOC, YSLOC, MXDEAD, MXCWD, NCWD, &
         &NDEAD, ISNSP, ISTATUS, IYRCOD, CWDDIA, CWDDIR, CWDLEN, CWDPIL, CWDWT, FALLDIR, &
         &SNGCNWT, SNGDIA, SNGLEN
    implicit none

    !     set and/or gets the named SVS object attributes
    !     name    = char string of the variable name, (case sensitive)
    !     nch     = the number of characters in "name"
    !     action  = char string that is one of "set" or "get" (case sensitive)
    !     nobjs   = the number of objects, length of data
    !     attr    = a vector of length data, always "double"
    !     rtnCode = 0 is OK,
    !               1= "name" not found,
    !               2= nobjs is greater than the corresponding max, no data transfered.
    !               3= there were more/fewer than nobjs.
    !               4= the length of the "name" string was too big or small

    ! Common blocks
    include "PRGPRM.f90"


    ! Variables
    integer :: nch,rtnCode,nobjs
    real(kind = 8)      :: attr(nobjs)
    character(len=10) :: name
    character(len=4)  :: action

    if (.not.VARIANT_SELECTED()) then
       rtnCode = FVS_NO_VARIANT
       return
    end if

    if (nch == 0 .or. nch > 10) then
       rtnCode = 4
       return
    end if

    name = name(1:nch)
    action = action(1:3)

    rtnCode = 0
    select case(name)

       !     ALL object section (the locations, etc):

    case ("objtype")
       if (nobjs > MXSVOB) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NSVOBJ) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = IOBJTP(:nsvobj)
       if (action=="set") IOBJTP(:nsvobj) = int(attr,4)

    case ("objindex")
       if (nobjs > MXSVOB) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NSVOBJ) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = IS2F(:nsvobj)
       if (action=="set") IS2F(:nsvobj) = int(attr,4)

    case ("xloc")
       if (nobjs > MXSVOB) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NSVOBJ) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = XSLOC(:nsvobj)
       if (action=="set") XSLOC(:nsvobj) = real(attr,4)

    case ("yloc")
       if (nobjs > MXSVOB) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NSVOBJ) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = YSLOC(:nsvobj)
       if (action=="set") YSLOC(:nsvobj) = real(attr,4)

       !     SNAG section:

    case ("snagdbh")
       if (nobjs > MXDEAD) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NDEAD) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = SNGDIA(:ndead)
       if (action=="set") SNGDIA(:ndead) = real(attr,4)

    case ("snaglen")
       if (nobjs > MXDEAD) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NDEAD) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = SNGLEN(:ndead)
       if (action=="set") SNGLEN(:ndead) = real(attr,4)

    case ("snagyear")
       if (nobjs > MXDEAD) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NDEAD) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = IYRCOD(:ndead)
       if (action=="set") IYRCOD(:ndead) = int(attr,4)

    case ("snagspp")
       if (nobjs > MXDEAD) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NDEAD) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = ISNSP(:ndead)
       if (action=="set") ISNSP(:ndead) = int(attr,4)

    case ("snagfdir")
       if (nobjs > MXDEAD) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NDEAD) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = FALLDIR(:ndead)
       if (action=="set") FALLDIR(:ndead) = real(attr,4)

    case ("snagstat")
       if (nobjs > MXDEAD) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NDEAD) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = ISTATUS(:ndead)
       if (action=="set") ISTATUS(:ndead) = int(attr,4)

    case ("snagwt0")
       if (nobjs > MXDEAD) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NDEAD) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = SNGCNWT(:ndead,0)
       if (action=="set") SNGCNWT(:ndead,0) = real(attr,4)

    case ("snagwt1")
       if (nobjs > MXDEAD) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NDEAD) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = SNGCNWT(:ndead,1)
       if (action=="set") SNGCNWT(:ndead,1) = real(attr,4)

    case ("snagwt2")
       if (nobjs > MXDEAD) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NDEAD) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = SNGCNWT(:ndead,2)
       if (action=="set") SNGCNWT(:ndead,2) = real(attr,4)

    case ("snagwt3")
       if (nobjs > MXDEAD) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NDEAD) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = SNGCNWT(:ndead,3)
       if (action=="set") SNGCNWT(:ndead,3) = real(attr,4)

       !     CWD section:

    case ("cwddia")
       if (nobjs > MXCWD) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NCWD) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = cwddia(:ncwd)
       if (action=="set") cwddia(:ncwd) = real(attr,4)

    case ("cwdlen")
       if (nobjs > MXCWD) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NCWD) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = cwdlen(:ncwd)
       if (action=="set") cwdlen(:ncwd) = real(attr,4)

    case ("cwdpil")
       if (nobjs > MXCWD) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NCWD) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = cwdpil(:ncwd)
       if (action=="set") cwdpil(:ncwd) = real(attr,4)

    case ("cwddir")
       if (nobjs > MXCWD) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NCWD) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = cwddir(:ncwd)
       if (action=="set") cwddir(:ncwd) = real(attr,4)

    case ("cwdwt")
       if (nobjs > MXCWD) then
          attr = 0
          rtnCode = 2
          return
       end if
       if (nobjs /= NCWD) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = cwdwt(:ncwd)
       if (action=="set") cwdwt(:ncwd) = real(attr,4)

    case default
       rtnCode = 1
       attr = 0
    end select

    return
  end subroutine fvsSVSObjData

  subroutine fvsFFEAttrs(name,nch,action,nobjs,attr,rtnCode)
    use VARCFG_MOD, only: CFG_MAXSP
    use FMCOM_MOD, only: TFALL
    implicit none

    !     set and/or gets the named FFE variables
    !     name    = char string of the variable name, (case sensitive)
    !     nch     = the number of characters in "name"
    !     action  = char string that is one of "set" or "get" (case sensitive)
    !     nobjs   = the number of objects, length of data
    !     attr    = a vector of length data, always "double"
    !     rtnCode = 0 is OK,
    !               1= "name" not found,
    !               2= nobjs is greater than the corresponding max, no data transfered.
    !               3= there were more/fewer than nobjs.
    !               4= the length of the "name" string was too big or small

    ! Common blocks
    include "PRGPRM.f90"
    include 'FMPARM.f90'


    ! Variables
    integer :: nch,rtnCode,nobjs
    real(kind = 8)      :: attr(nobjs)
    character(len=10) :: name
    character(len=4)  :: action

    if (.not.VARIANT_SELECTED()) then
       rtnCode = FVS_NO_VARIANT
       return
    end if

    if (nch == 0 .or. nch > 10) then
       rtnCode = 4
       return
    end if

    name = name(1:nch)
    action = action(1:3)

    rtnCode = 0

    select case(name)

    case ("fallyrs0")
       if (nobjs /= CFG_MAXSP) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = TFALL(1:CFG_MAXSP,0)
       if (action=="set") TFALL(1:CFG_MAXSP,0) = real(attr,4)

    case ("fallyrs1")
       if (nobjs /= CFG_MAXSP) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = TFALL(1:CFG_MAXSP,1)
       if (action=="set") TFALL(1:CFG_MAXSP,1) = real(attr,4)

    case ("fallyrs2")
       if (nobjs /= CFG_MAXSP) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = TFALL(1:CFG_MAXSP,2)
       if (action=="set") TFALL(1:CFG_MAXSP,2) = real(attr,4)

    case ("fallyrs3")
       if (nobjs /= CFG_MAXSP) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = TFALL(1:CFG_MAXSP,3)
       if (action=="set") TFALL(1:CFG_MAXSP,3) = real(attr,4)

    case ("fallyrs4")
       if (nobjs /= CFG_MAXSP) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = TFALL(:CFG_MAXSP,4)
       if (action=="set") TFALL(:CFG_MAXSP,4) = real(attr,4)

    case ("fallyrs5")
       if (nobjs /= CFG_MAXSP) then
          attr = 0
          rtnCode = 3
          return
       end if
       if (action=="get") attr = TFALL(:CFG_MAXSP,5)
       if (action=="set") TFALL(:CFG_MAXSP,5) = real(attr,4)

    case default
       rtnCode = 1
       attr = 0
    end select

    return
  end subroutine fvsFFEAttrs

  subroutine fvsUnitConversion(name,nch,value,rtnCode)
    use METRIC_MOD, only: CMTOIN, CMTOFT, MTOIN, MTOFT, INTOCM, FTTOCM, INTOM, FTTOM, M2TOFT2, &
         &HATOACR, FT2TOM2, ACRTOHA, M3TOFT3, FT3TOM3, KGTOLB, TMTOTI, LBTOKG, TITOTM, &
         &M2PHATOFT2PACR, M3PHATOFT3PACR, FT2PACRTOM2PHA, FT3PACRTOM3PHA, MITOKM, KMTOMI, &
         &FTOC1, FTOC2, CTOF1, CTOF2, BTUTOKJ
    implicit none

    !     get the named unit conversion
    !     name    = char string of the variable name (case sensitive)
    !     rtnCode = 0 is OK,
    !               1= "name" not found,


    ! Common blocks

    ! Variables
    integer :: nch,rtnCode
    real(kind = 8)       :: value
    character(len=15)  :: name

    rtnCode = 0
    if (nch == 0 .or. nch > 15) then
       rtnCode = 1
       return
    end if

    select case(name(1:nch))

    case ("CMtoIN")
       value = CMtoIN
    case ("CMtoFT")
       value = CMtoFT
    case ("MtoIN")
       value = MtoIN
    case ("MtoFT")
       value = MtoFT
    case ("KMtoMI")
       value = KMtoMI
    case ("M2toFT2")
       value = M2toFT2
    case ("HAtoACR")
       value = HAtoACR
    case ("M3toFT3")
       value = M3toFT3
    case ("KGtoLB")
       value = KGtoLB
    case ("TMtoTI")
       value = TMtoTI
    case ("CtoF1")
       value = CtoF1
    case ("CtoF2")
       value = CtoF2
    case ("INtoCM")
       value = INtoCM
    case ("FTtoCM")
       value = FTtoCM
    case ("INtoM")
       value = INtoM
    case ("FTtoM")
       value = FTtoM
    case ("MItoKM")
       value = MItoKM
    case ("FT2toM2")
       value = FT2toM2
    case ("ACRtoHA")
       value = ACRtoHA
    case ("FT3toM3")
       value = FT3toM3
    case ("LBtoKG")
       value = LBtoKG
    case ("TItoTM")
       value = TItoTM
    case ("FtoC1")
       value = FtoC1
    case ("FtoC2")
       value = FtoC2
    case ("BTUtoKJ")
       value = BTUtoKJ
    case ("M2pHAtoFT2pACR")
       value = M2pHAtoFT2pACR
    case ("M3pHAtoFT3pACR")
       value = M3pHAtoFT3pACR
    case ("FT2pACRtoM2pHA")
       value = FT2pACRtoM2pHA
    case ("FT3pACRtoM3pHA")
       value = FT3pACRtoM3pHA
    case default
       rtnCode = 1
    end select
    return
  end subroutine fvsUnitConversion

end module APISUBS_MOD
