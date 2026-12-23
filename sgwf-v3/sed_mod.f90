!-----------------------------------------------------------------------------
!
! SED_MOD
!
! Sediment transport module coupled to the Muskingum-Cunge routing of SF.
! Used by the program SF_SED (copy of SF with sediment calls added).
!
! Contents:
!   load_sed      reads input_sed.dat
!   sed_alloc     allocates the sediment arrays (after load_input)
!   sed_lateral   hillslope sediment production (MUSLE, event based) for
!                 nodes and links, distributed in time with the surface
!                 runoff hydrograph
!   mc_sed        sediment routing/balance on one link for one time step
!   sed_balance   global mass balance check
!   save_sed      output files
!
! Units: SI (kg, kg/s, m, s). MUSLE yield is computed in tonnes per event.
!
! Hydraulics are derived from the same power laws used by mc_sf:
!   W = Wsn Q^b1 ,  P = Psn Q^d1 ,  Q = ks A^(5/3) P^(-2/3) sin(beta)^(1/2)
!
! One-way coupling: sediment does not feed back on the hydraulics (bed level
! changes are not used by the flow routing). Valid at flood-event scale.
!
!-----------------------------------------------------------------------------

module sed_mod

use iso_fortran_env
use sgwf_mod

implicit none

integer(int64) :: nc_sed, nt_sed

! physical constants
real(real64) :: rho_w=1000.0D0, rho_s=2650.0D0, grav=9.81D0, nu_w=1.0D-6
real(real64) :: poros=0.4D0

! limits between transport regimes (m)
real(real64) :: d_fine_max=6.25D-5, d_gravel_min=2.0D-3

! fine sediment erosion
real(real64) :: tau_ce=1.0D0      ! critical shear stress for erosion (Pa)
real(real64) :: M_ero=1.0D-4      ! erosion rate constant (kg m-2 s-1)

! bed
real(real64) :: hb0=0.3D0         ! thickness of the erodible bed layer (m)
real(real64) :: Q_bf=10.0D0       ! reference discharge for the bed width (m3/s)

! MUSLE factors (uniform in this version)
! K in SWAT units (numerically equal to the US customary K, typically 0.1-0.5;
! the SI value t ha h /(ha MJ mm) is about 0.1317 times smaller)
real(real64) :: K_usle=0.30D0, LS_usle=1.0D0, C_usle=0.1D0, P_usle=1.0D0, CFRG_usle=1.0D0

! runoff used by MUSLE = Q_hm_sf + f_gwf_musle * Q_hm_gwf  (0 = surface only, 1 = all lateral flow)
real(real64) :: f_gwf_musle=1.0D0

real(real64), allocatable :: d_c(:), f_hill(:), f_bed(:)
real(real64), allocatable :: node_Qs(:,:,:)    ! (0:nt, class, node)  kg/s inflow to node
real(real64), allocatable :: link_Qs(:,:,:)    ! (0:nt, class, link)  kg/s outflow of link
real(real64), allocatable :: node_Y(:), link_Y(:)       ! MUSLE yield (t/event)
real(real64), allocatable :: node_V(:), link_V(:)       ! surface runoff volume (m3)
real(real64), allocatable :: node_Ah(:), link_Ah(:)     ! lateral area (m2)
real(real64), allocatable :: link_Mbed(:,:)             ! (class, link) bed mass (kg)
real(real64), allocatable :: link_Mbed0(:,:)            ! (class, link) initial bed mass (kg)
real(real64), allocatable :: link_Mtr(:,:)              ! (class, link) mass in transit in the link (kg)
logical, allocatable :: link_bed_init(:)

! MUSLE factors per node and per link (default = uniform values, optionally
! overwritten by sed_par_node.csv / sed_par_link.csv)
real(real64), allocatable :: node_K(:), node_LS(:), node_C(:), node_Psup(:)
real(real64), allocatable :: link_K(:), link_LS(:), link_C(:), link_Psup(:)

real(real64) :: tot_lat_kg=0.0D0, tot_bed0_kg=0.0D0

contains

!-----------------------------------------------------------------------------
!
! LOAD_SED
!
!-----------------------------------------------------------------------------

subroutine load_sed()

implicit none

integer(int64) :: n_file, ic
character(len=512) :: row
real(real64) :: s_h, s_b

n_file=49
open(n_file,file='input_sed.dat',form='formatted',action='read',status='old',iostat=ic)
if (ic/=0) stop 'error: input_sed.dat not found'

write(6,'(a)') ''//achar(27)//'[38;2;160;73;80m---------------------------------------------------------------------------'
write(6,'(a)') '! SEDIMENT parameters'
write(6,'(a)') '---------------------------------------------------------------------------'

call rrow(n_file,row,ic)
if (ic/=0) stop 'error when reading input_sed.dat, nc_sed'
read(row,*,iostat=ic) nc_sed
if (ic/=0 .or. nc_sed<1) stop 'error when reading input_sed.dat, nc_sed'
write(6,'(a,i4)') 'number of grain classes = ', nc_sed

allocate(d_c(nc_sed), f_hill(nc_sed), f_bed(nc_sed))

call rrow(n_file,row,ic)
read(row,*,iostat=ic) d_c
if (ic/=0) stop 'error when reading input_sed.dat, d_c'
write(6,'(a,10es10.2)') 'grain diameters (m) = ', d_c

call rrow(n_file,row,ic)
read(row,*,iostat=ic) f_hill
if (ic/=0) stop 'error when reading input_sed.dat, f_hill'

call rrow(n_file,row,ic)
read(row,*,iostat=ic) f_bed
if (ic/=0) stop 'error when reading input_sed.dat, f_bed'

s_h=sum(f_hill)
s_b=sum(f_bed)
if (abs(s_h-1.0D0)>1.0D-6) then
   write(6,'(a,f8.4,a)') 'WARNING: f_hill sums to ', s_h, ', normalized to 1'
end if
if (abs(s_b-1.0D0)>1.0D-6) then
   write(6,'(a,f8.4,a)') 'WARNING: f_bed sums to ', s_b, ', normalized to 1'
end if
f_hill=f_hill/s_h
f_bed=f_bed/s_b
write(6,'(a,10f8.3)') 'hillslope fractions = ', f_hill
write(6,'(a,10f8.3)') 'bed fractions = ', f_bed

call rrow(n_file,row,ic); read(row,*,iostat=ic) rho_s
if (ic/=0) stop 'error when reading input_sed.dat, rho_s'
call rrow(n_file,row,ic); read(row,*,iostat=ic) poros
if (ic/=0) stop 'error when reading input_sed.dat, poros'
call rrow(n_file,row,ic); read(row,*,iostat=ic) hb0
if (ic/=0) stop 'error when reading input_sed.dat, hb0'
call rrow(n_file,row,ic); read(row,*,iostat=ic) Q_bf
if (ic/=0) stop 'error when reading input_sed.dat, Q_bf'
call rrow(n_file,row,ic); read(row,*,iostat=ic) tau_ce
if (ic/=0) stop 'error when reading input_sed.dat, tau_ce'
call rrow(n_file,row,ic); read(row,*,iostat=ic) M_ero
if (ic/=0) stop 'error when reading input_sed.dat, M_ero'
call rrow(n_file,row,ic); read(row,*,iostat=ic) K_usle
if (ic/=0) stop 'error when reading input_sed.dat, K_usle'
call rrow(n_file,row,ic); read(row,*,iostat=ic) LS_usle
if (ic/=0) stop 'error when reading input_sed.dat, LS_usle'
call rrow(n_file,row,ic); read(row,*,iostat=ic) C_usle
if (ic/=0) stop 'error when reading input_sed.dat, C_usle'
call rrow(n_file,row,ic); read(row,*,iostat=ic) P_usle
if (ic/=0) stop 'error when reading input_sed.dat, P_usle'
call rrow(n_file,row,ic); read(row,*,iostat=ic) CFRG_usle
if (ic/=0) stop 'error when reading input_sed.dat, CFRG_usle'
call rrow(n_file,row,ic); read(row,*,iostat=ic) f_gwf_musle
if (ic/=0) stop 'error when reading input_sed.dat, f_gwf_musle'

write(6,'(a,f8.1)') 'rho_s (kg/m3) = ', rho_s
write(6,'(a,f8.3)') 'bed porosity = ', poros
write(6,'(a,f8.3)') 'erodible bed layer hb0 (m) = ', hb0
write(6,'(a,f8.3)') 'reference discharge Q_bf (m3/s) = ', Q_bf
write(6,'(a,f8.3)') 'tau_ce (Pa) = ', tau_ce
write(6,'(a,es10.2)') 'M_ero (kg/m2/s) = ', M_ero
write(6,'(a,5f8.3)') 'MUSLE K, LS, C, P, CFRG = ', K_usle, LS_usle, C_usle, P_usle, CFRG_usle
write(6,'(a,f8.3)') 'MUSLE runoff = Q_hm_sf + f * Q_hm_gwf, f = ', f_gwf_musle
write(6,'(a)') '---------------------------------------------------------------------------'//achar(27)//'[0m'

close(n_file)

end subroutine load_sed

!-----------------------------------------------------------------------------
!
! SED_ALLOC
!
!-----------------------------------------------------------------------------

subroutine sed_alloc()

implicit none

nt_sed=nr_sf*(k_fsim-(k_isim-1))

allocate(node_Qs(0:nt_sed,nc_sed,n_node))
allocate(link_Qs(0:nt_sed,nc_sed,n_link))
allocate(node_Y(n_node), node_V(n_node), node_Ah(n_node))
allocate(link_Y(n_link), link_V(n_link), link_Ah(n_link))
allocate(link_Mbed(nc_sed,n_link), link_Mbed0(nc_sed,n_link), link_bed_init(n_link))
allocate(link_Mtr(nc_sed,n_link))
link_Mtr=0.0D0
allocate(node_K(n_node), node_LS(n_node), node_C(n_node), node_Psup(n_node))
allocate(link_K(n_link), link_LS(n_link), link_C(n_link), link_Psup(n_link))

node_K=K_usle
node_LS=LS_usle
node_C=C_usle
node_Psup=P_usle
link_K=K_usle
link_LS=LS_usle
link_C=C_usle
link_Psup=P_usle
call read_musle_par('sed_par_node.csv', 1_int64)
call read_musle_par('sed_par_link.csv', 2_int64)

node_Qs=0.0D0
link_Qs=0.0D0
node_Y=0.0D0
link_Y=0.0D0
node_V=0.0D0
link_V=0.0D0
node_Ah=0.0D0
link_Ah=0.0D0
link_Mbed=0.0D0
link_Mbed0=0.0D0
link_bed_init=.false.

write(6,'(a,f10.1,a)') 'sediment arrays: ', &
   & 8.0D0*real(nt_sed+1,real64)*real(nc_sed,real64)*real(n_node+n_link,real64)/1.0D6, ' MB'

end subroutine sed_alloc

!-----------------------------------------------------------------------------
!
! READ_MUSLE_PAR
!
! Optional CSV with MUSLE factors per element (typ=1 nodes, typ=2 links):
!   id,K,LS,C,P        (first line is a header, ids as id_node / id_link)
! Elements not listed keep the uniform values of input_sed.dat.
!
!-----------------------------------------------------------------------------

subroutine read_musle_par(fname, typ)

implicit none

character(len=*), intent(in) :: fname
integer(int64), intent(in) :: typ

integer(int64) :: ic, id, i, n_el, n_read, n_miss
real(real64) :: Kv, LSv, Cv, Pv
integer(int64), allocatable :: idx(:)
integer(int64) :: id_max
character(len=512) :: row
logical :: ex

inquire(file=fname, exist=ex)
if (.not. ex) then
   write(6,'(a,a,a)') 'no ', fname, ': uniform MUSLE factors'
   return
end if

if (typ==1) then
   n_el=n_node
   id_max=maxval(node(:)%id_node)
else
   n_el=n_link
   id_max=maxval(link(:)%id_link)
end if

allocate(idx(0:id_max))
idx=0
do i=1,n_el
   if (typ==1) then
      idx(node(i)%id_node)=i
   else
      idx(link(i)%id_link)=i
   end if
end do

open(59,file=fname,form='formatted',action='read',status='old')
read(59,'(a)',iostat=ic) row     ! header
n_read=0
n_miss=0
do
   read(59,'(a)',iostat=ic) row
   if (ic/=0) exit
   if (len_trim(row)==0) cycle
   read(row,*,iostat=ic) id, Kv, LSv, Cv, Pv
   if (ic/=0) stop 'error when reading the MUSLE parameter csv'
   if (id<0 .or. id>id_max) then
      n_miss=n_miss+1
   else if (idx(id)==0) then
      n_miss=n_miss+1
   else
      if (typ==1) then
         node_K(idx(id))=Kv; node_LS(idx(id))=LSv; node_C(idx(id))=Cv; node_Psup(idx(id))=Pv
      else
         link_K(idx(id))=Kv; link_LS(idx(id))=LSv; link_C(idx(id))=Cv; link_Psup(idx(id))=Pv
      end if
      n_read=n_read+1
   end if
end do
close(59)

write(6,'(a,a,a,i8,a,i8,a)') fname, ': ', 'read ', n_read, ' elements, ', n_miss, ' ids not found'

end subroutine read_musle_par

!-----------------------------------------------------------------------------
!
! MUSLE  (SWAT form)
!
! Y (t) = 11.8 (Qsurf*qpeak*Ahru)^0.56 K C P LS CFRG
! Qsurf in mm, qpeak in m3/s, Ahru in ha, K in 0.013 t m2 h /(m3 t cm)
!
!-----------------------------------------------------------------------------

function musle(Vq, qp, Am2, Kf, LSf, Cf, Pf) result(Y)

implicit none

real(real64), intent(in) :: Vq, qp, Am2, Kf, LSf, Cf, Pf
real(real64) :: Y
real(real64) :: Qmm, Aha

Y=0.0D0
if (Vq<=0.0D0 .or. qp<=0.0D0 .or. Am2<=0.0D0) return

Qmm=Vq/Am2*1.0D3
Aha=Am2/1.0D4
Y=11.8D0*(Qmm*qp*Aha)**0.56D0*Kf*Cf*Pf*LSf*CFRG_usle

end function musle

!-----------------------------------------------------------------------------
!
! SED_LATERAL
!
! Event yield of every node and link hillslope area; the yield is spread in
! time proportionally to the surface runoff hydrograph (Q_hm_sf).
! Node lateral sediment is stored directly in node_Qs (kg/s).
! Link lateral sediment is computed on the fly in the time loop from
! link_Y, link_V and Q_hm_sf.
!
!-----------------------------------------------------------------------------

subroutine sed_lateral()

implicit none

integer(int64) :: i, kt
real(real64) :: qp
real(real64), allocatable :: qeff(:)

allocate(qeff(nt_sed))
delta_tt=delta_t/real(nr_sf,real64)

do cnt_nd=1,n_node
   node_Ah(cnt_nd)=real(maxval(node(cnt_nd)%A),real64)*delta_x*delta_y
   qeff=node(cnt_nd)%Q_hm_sf(1:nt_sed)+f_gwf_musle*node(cnt_nd)%Q_hm_gwf(1:nt_sed)
   node_V(cnt_nd)=sum(qeff)*delta_tt
   qp=maxval(qeff)
   node_Y(cnt_nd)=musle(node_V(cnt_nd),qp,node_Ah(cnt_nd), &
      & node_K(cnt_nd),node_LS(cnt_nd),node_C(cnt_nd),node_Psup(cnt_nd))
   if (node_V(cnt_nd)>0.0D0 .and. node_Y(cnt_nd)>0.0D0) then
      do i=1,nc_sed
         do kt=1,nt_sed
            node_Qs(kt,i,cnt_nd)=node_Y(cnt_nd)*1.0D3*f_hill(i)*qeff(kt)/node_V(cnt_nd)
         end do
      end do
      tot_lat_kg=tot_lat_kg+node_Y(cnt_nd)*1.0D3
   end if
end do

do cnt_lk=1,n_link
   link_Ah(cnt_lk)=real(maxval(link(cnt_lk)%A),real64)*delta_x*delta_y
   qeff=link(cnt_lk)%Q_hm_sf(1:nt_sed)+f_gwf_musle*link(cnt_lk)%Q_hm_gwf(1:nt_sed)
   link_V(cnt_lk)=sum(qeff)*delta_tt
   qp=maxval(qeff)
   link_Y(cnt_lk)=musle(link_V(cnt_lk),qp,link_Ah(cnt_lk), &
      & link_K(cnt_lk),link_LS(cnt_lk),link_C(cnt_lk),link_Psup(cnt_lk))
   if (link_V(cnt_lk)>0.0D0) tot_lat_kg=tot_lat_kg+link_Y(cnt_lk)*1.0D3
end do

end subroutine sed_lateral

!-----------------------------------------------------------------------------
!
! MC_SED
!
! Sediment balance of link lk for one time step dt.
! Qm = mean discharge of the step (m3/s), Qs_* in kg/s.
!
! fines  (d < d_fine_max)     : deposition with settling velocity over the
!                               residence time, erosion Partheniades type
! sand   (d_fine_max..2 mm)   : Engelund-Hansen total load capacity
! gravel (d > 2 mm)           : Wong-Parker bedload capacity
! sand and gravel: Qs_out = min(supply incl. bed, capacity)
!
!-----------------------------------------------------------------------------

subroutine mc_sed(lk, RAf, Wsn, b1sn, Psn, d1sn, rkS, slope, rL, Qm, dt, Qs_in, Qs_lat, Qs_out)

implicit none

integer(int64), intent(in) :: lk
real(real64), intent(in) :: RAf     ! upslope area / basin area, scales the reference discharge
real(real64), intent(in) :: Wsn, b1sn, Psn, d1sn, rkS, slope, rL, Qm, dt
real(real64), intent(in) :: Qs_in(nc_sed), Qs_lat(nc_sed)
real(real64), intent(out) :: Qs_out(nc_sed)

integer(int64) :: i
real(real64), parameter :: Qmin=1.0D-3
real(real64) :: sb, Qh, Wd, Pw, Ar, Rh, Vel, hd, tau, Cf, tres
real(real64) :: sg, dd, ws, Dstar, fd, E_pot, E_lim, Dep
real(real64) :: theta, Phi, qvol, Cap, Qav, Wref
real(real64) :: vs, Meq, Mp, fo, er

sb=sin(atan(slope))
Qh=max(Qm,Qmin)

Wd=Wsn*Qh**b1sn
Pw=Psn*Qh**d1sn
Ar=(Qh**(1.0D0+2.0D0*d1sn/3.0D0)*Psn**(2.0D0/3.0D0)/(rkS*sqrt(sb)))**(3.0D0/5.0D0)
Rh=Ar/Pw
Vel=Qh/Ar
hd=Ar/Wd
tau=rho_w*grav*Rh*sb
Cf=grav*Rh*sb/Vel**2
tres=rL/Vel
sg=rho_s/rho_w

! initial bed mass, computed the first time the link is processed
if (.not. link_bed_init(lk)) then
   ! reference (bankfull) discharge of the link: Q_bf is given at the outlet
   ! and is scaled with the upslope area ratio
   Wref=Wsn*(Q_bf*max(RAf,1.0D-6)**0.8D0)**b1sn
   do i=1,nc_sed
      link_Mbed(i,lk)=rho_s*(1.0D0-poros)*hb0*Wref*rL*f_bed(i)
   end do
   link_Mbed0(:,lk)=link_Mbed(:,lk)
   tot_bed0_kg=tot_bed0_kg+sum(link_Mbed(:,lk))
   link_bed_init(lk)=.true.
end if

do i=1,nc_sed

   Qav=Qs_in(i)+Qs_lat(i)
   dd=d_c(i)

   if (Qm<Qmin) then
      ! no flow: everything is deposited (also the mass in transit)
      Qs_out(i)=0.0D0
      link_Mbed(i,lk)=link_Mbed(i,lk)+Qav*dt+link_Mtr(i,lk)
      link_Mtr(i,lk)=0.0D0

   else if (dd<d_fine_max) then
      ! fines: settling and erosion
      Dstar=dd*((sg-1.0D0)*grav/nu_w**2)**(1.0D0/3.0D0)
      ws=nu_w/dd*(sqrt(10.36D0**2+1.049D0*Dstar**3)-10.36D0)
      fd=1.0D0-exp(-ws*tres/hd)
      Dep=Qav*fd
      E_pot=M_ero*max(tau/tau_ce-1.0D0,0.0D0)*Wd*rL
      E_lim=min(E_pot,link_Mbed(i,lk)/dt)
      Qs_out(i)=Qav-Dep+E_lim
      link_Mbed(i,lk)=link_Mbed(i,lk)+(Dep-E_lim)*dt

   else
      ! sand and gravel: capacity limited
      theta=tau/(rho_w*grav*(sg-1.0D0)*dd)
      if (dd<=d_gravel_min) then
         Phi=0.05D0*theta**2.5D0/Cf                    ! Engelund-Hansen
      else
         Phi=3.97D0*max(theta-0.0495D0,0.0D0)**1.5D0   ! Wong-Parker
      end if
      qvol=Phi*sqrt((sg-1.0D0)*grav*dd**3)            ! m2/s
      Cap=qvol*Wd*rho_s                                ! kg/s

      ! velocity of the particles: sand as mostly suspended (fraction of the flow velocity),
      ! gravel as bedload (van Rijn, 1984)
      if (dd<=d_gravel_min) then
         vs=0.8D0*Vel
      else
         vs=1.5D0*max(theta-0.047D0,0.0D0)**0.6D0*sqrt((sg-1.0D0)*grav*dd)
      end if
      vs=min(max(vs,1.0D-4),Vel)

      ! transit store: the capacity flux Cap corresponds to the equilibrium mass
      ! Meq = Cap*L/vs resident in the link; the excess is deposited, the deficit
      ! is eroded from the bed (if available); then the mass in transit moves downstream
      Mp=link_Mtr(i,lk)+Qav*dt
      Meq=Cap*rL/vs
      if (Mp>Meq) then
         link_Mbed(i,lk)=link_Mbed(i,lk)+(Mp-Meq)
         Mp=Meq
      else
         er=min(Meq-Mp,link_Mbed(i,lk))
         link_Mbed(i,lk)=link_Mbed(i,lk)-er
         Mp=Mp+er
      end if
      fo=1.0D0-exp(-vs*dt/rL)
      Qs_out(i)=Mp*fo/dt
      link_Mtr(i,lk)=Mp*(1.0D0-fo)
   end if

   if (link_Mbed(i,lk)<0.0D0) link_Mbed(i,lk)=0.0D0

end do

end subroutine mc_sed

!-----------------------------------------------------------------------------
!
! SED_BALANCE
!
! Global mass balance: lateral input + initial bed = export + final bed
! The export is the sediment flux entering the outlet node.
!
!-----------------------------------------------------------------------------

subroutine sed_balance(id_out)

implicit none

integer(int64), intent(in) :: id_out
real(real64) :: exp_kg, bed_end_kg, err
integer(int64) :: i

exp_kg=0.0D0
do i=1,nc_sed
   exp_kg=exp_kg+sum(node_Qs(1:nt_sed,i,id_out))*delta_tt
end do
bed_end_kg=sum(link_Mbed)

write(6,*) ' '
write(6,'(a)') 'SEDIMENT mass balance (t)'
write(6,'(a,f14.3)') '  hillslope input (MUSLE)  = ', tot_lat_kg/1.0D3
write(6,'(a,f14.3)') '  initial bed storage      = ', tot_bed0_kg/1.0D3
write(6,'(a,f14.3)') '  exported at the outlet   = ', exp_kg/1.0D3
write(6,'(a,f14.3)') '  final bed storage        = ', bed_end_kg/1.0D3
write(6,'(a,f14.3)') '  still in transit at end  = ', sum(link_Mtr)/1.0D3
err=tot_lat_kg+tot_bed0_kg-exp_kg-bed_end_kg-sum(link_Mtr)
write(6,'(a,es14.3,a)') '  balance error            = ', err/1.0D3, ' t'
write(6,*) ' '

end subroutine sed_balance

!-----------------------------------------------------------------------------
!
! SAVE_SED
!
! link_sed.bin : for each link, link_Qs(0:nt,nc) stream, double, class by class
! node_sed.bin : for each node, node_Qs(0:nt,nc)
! sed_link_summary.csv : per link yield and final bed mass
!
!-----------------------------------------------------------------------------

subroutine save_sed()

implicit none

integer(int64) :: i

write(6,'(a)') 'saving file node_sed.bin...'
open(60,file='node_sed.bin',access='stream',status='replace',form='unformatted')
do cnt_nd=1,n_node
   write(60) node_Qs(:,:,cnt_nd)
end do
close(60)

write(6,'(a)') 'saving file link_sed.bin...'
open(61,file='link_sed.bin',access='stream',status='replace',form='unformatted')
do cnt_lk=1,n_link
   write(61) link_Qs(:,:,cnt_lk)
end do
close(61)

write(6,'(a)') 'saving file sed_link_summary.csv...'
open(62,file='sed_link_summary.csv',status='replace',form='formatted')
write(62,'(a)',advance='no') 'id_link,area_m2,V_sf_m3,Y_musle_t'
do i=1,nc_sed
   write(62,'(a,i0)',advance='no') ',bed_ini_kg_c', i
end do
do i=1,nc_sed
   write(62,'(a,i0)',advance='no') ',bed_end_kg_c', i
end do
write(62,*)
do cnt_lk=1,n_link
   write(62,'(i0,3(a,es14.6))',advance='no') link(cnt_lk)%id_link, ',', link_Ah(cnt_lk), ',', &
      & link_V(cnt_lk), ',', link_Y(cnt_lk)
   do i=1,nc_sed
      write(62,'(a,es14.6)',advance='no') ',', link_Mbed0(i,cnt_lk)
   end do
   do i=1,nc_sed
      write(62,'(a,es14.6)',advance='no') ',', link_Mbed(i,cnt_lk)
   end do
   write(62,*)
end do
close(62)

! same for the nodes hillslope yield
open(63,file='sed_node_summary.csv',status='replace',form='formatted')
write(63,'(a)') 'id_node,area_m2,V_sf_m3,Y_musle_t'
do cnt_nd=1,n_node
   write(63,'(i0,3(a,es14.6))') node(cnt_nd)%id_node, ',', node_Ah(cnt_nd), ',', &
      & node_V(cnt_nd), ',', node_Y(cnt_nd)
end do
close(63)

end subroutine save_sed

end module sed_mod
