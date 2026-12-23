!-----------------------------------------------------------------------------
!
! THALweg NETwork Horton Stream Order LENGTH method construction
!
! The subroutine thal_net_hso_length define the thalweg network. If necessary
! the dowslope path that spill out from saddles of endorheic basins is traced.
! At each junction the main channel of the thalweg newtwork is defined as 
! the channel with the maximum upslope length.
!
!-----------------------------------------------------------------------------

subroutine thal_net_hso_length

use pnt_net

implicit none

integer (kind=ISP) :: cnt_el, cnt_qoi, ninf_ch
integer (kind=ISP), pointer :: curr_ch, curr_fldir
integer (kind=ISP) :: i_curr, j_curr, i_mat, j_mat
integer (kind=ISP) :: cnt_taop
integer (kind=ISP) :: inet=0
integer (kind=ISP), pointer :: id_dr

interface
subroutine dwnslp_hso(id_dr_in)
use pnt_net
implicit none
integer (kind=ISP), pointer, intent(IN) :: id_dr_in
integer (kind=ISP), pointer :: id_dr_sub
integer (kind=ISP) :: cnt_el, ninf_ch, dwn
integer (kind=ISP), pointer :: curr_ch, curr_fldir  !, in_ch
integer (kind=ISP) :: i_curr, j_curr, i_mat, j_mat
integer (kind=ISP) :: cnt_taop
end subroutine dwnslp_hso
end interface

interface
  subroutine qsort_pt(nel,arr,brr)
  use pnt_net
  implicit none
  integer(IEP) nel
  type(Z_type), intent(inout), dimension(:) :: arr
  type(qoi_type), intent(inout), dimension(:) :: brr
  end subroutine qsort_pt
end interface

call cpu_time(start_time)

allocate(Zarr(n_drpt))
allocate(qoi(n_drpt))

allocate(dr_pt_in(n_drpt))
deallocate(dr_net)
allocate(dr_net(n_drpt))

do cnt_qoi=1,n_drpt
   Zarr(cnt_qoi)%Z => dr_pt(cnt_qoi)%Z
   qoi(cnt_qoi)%id_pnt => dr_pt(cnt_qoi)%id_pnt
   dr_pt(cnt_qoi)%A_in=0_ISP 
   nullify(dr_pt(cnt_qoi)%id_ch)
   dr_net(cnt_qoi)%id_ch=0_ISP
   dr_net(cnt_qoi)%length=0_RSP  
end do

call qsort_pt(n_drpt,Zarr,qoi)


! elevations of DTM cells stored in dr_pt are evaluated in descending order
do cnt_qoi=n_drpt,1,-1  
    id_dr => qoi(cnt_qoi)%id_pnt
    i_curr=dr_pt(id_dr)%i
    j_curr=dr_pt(id_dr)%j
    if (dr_pt(id_dr)%ninf == 0_ISP .and. dr_pt(id_dr)%id_endo >= 0_ISP) then  ! (1)
      ! if (dr_pt(id_dr)%ninf == 0_ISP) then  ! (1)
      if (associated(dr_pt(id_dr)%fldir) .or. associated(dr_pt(id_dr)%fldir_ss)) then  ! (2)
       if (associated(dr_pt(id_dr)%fldir_ss)) then   ! (3)
          curr_fldir => dr_pt(id_dr)%fldir_ss
          ! dr_pt(id_dr)%fldir => dr_pt(id_dr)%fldir_ss   ! aggiunto v3.2  ! commentato  v3.3.5 13/09/2023
       else   ! (3)
          curr_fldir => dr_pt(id_dr)%fldir
          dr_pt(id_dr)%fldir_ss => dr_pt(id_dr)%fldir   ! aggiunto v3.3.5 13/09/2023
       end if    ! (3)
       max_Z=dr_pt(id_dr)%Z                     
       if (curr_fldir > 0_ISP) then !(3bis)
       ! drainage network    
       if (dr_pt(id_dr)%A_in > 0_ISP) then  ! (4)
        ! channel points
        ! all upslope points are already considered
        curr_ch => dr_pt(id_dr)%id_ch
        allocate(taop(dr_net(curr_ch)%nel))
        do cnt_taop=1,dr_net(curr_ch)%nel
            taop(cnt_taop)%id_pnt => dr_net(curr_ch)%id_pnts(cnt_taop)%id_pnt
        end do
        dr_net(curr_ch)%nel=dr_net(curr_ch)%nel+1
        cnt_el=dr_net(curr_ch)%nel                                                            
        deallocate(dr_net(curr_ch)%id_pnts)
        allocate(dr_net(curr_ch)%id_pnts(cnt_el))
        do cnt_taop=1,cnt_el-1           
            dr_net(curr_ch)%id_pnts(cnt_taop)%id_pnt => taop(cnt_taop)%id_pnt  
        end do          
        deallocate(taop)
        dr_net(curr_ch)%sso=dr_net(curr_ch)%hso
        dr_net(curr_ch)%id_pnts(dr_net(curr_ch)%nel)%id_pnt => curr_fldir
        dr_net(curr_ch)%id_end_pt => curr_fldir ! id of the end point
        dr_net(curr_ch)%length=dr_net(curr_ch)%length+delta_x*((i_curr-dr_pt(curr_fldir)%i)**2 &
            +(j_curr-dr_pt(curr_fldir)%j)**2)**0.5
        i_mat=i_curr*2-1+(dr_pt(curr_fldir)%i-i_curr)
        j_mat=j_curr*2-1+(dr_pt(curr_fldir)%j-j_curr)  
        mat_id(i_mat,j_mat)%id_pnt => dr_net(curr_ch)%id_ch

        if ( dr_pt(curr_fldir)%A_in > 0) then  ! (5)
            ! Questo significa che è già stata elaborata in dr_net_ss e che il valore di upl è stato aggiornato
              ! se è già stato elaborato allora dr_pt_in è già allocato                        
            dr_pt_in(curr_fldir)%ninf=dr_pt_in(curr_fldir)%ninf+1_ISP
            ninf_ch=dr_pt_in(curr_fldir)%ninf
            dr_pt_in(curr_fldir)%inflow(ninf_ch)=dr_pt(id_dr)%id_ch
            if (dr_net(curr_ch)%sso == dr_net(dr_pt(curr_fldir)%id_ch)%sso) then  !(6)
                !upgrading order of the channel with greater length
             if (dr_net(curr_ch)%length > dr_pt(curr_fldir)%upl) then   !(6sub)
                ! feature point update as the main channel is the current
                dr_net(dr_pt(curr_fldir)%id_ch)%hso=dr_net(dr_pt(curr_fldir)%id_ch)%sso
                dr_net(curr_ch)%hso=dr_net(curr_ch)%hso+1
                dr_pt(curr_fldir)%upl=dr_net(curr_ch)%length
                dr_pt(curr_fldir)%id_ch => dr_net(curr_ch)%id_ch
                dr_pt(curr_fldir)%A_in=dr_pt(curr_fldir)%A_in+dr_pt(id_dr)%A_in+1_ISP 
                dr_pt(curr_fldir)%ninf=dr_pt(curr_fldir)%ninf-1_ISP
                dr_net(curr_ch)%id_ch_out => dr_pt(id_dr)%id_ch    
                  if (dr_pt(curr_fldir)%Z >= max_Z) then
                     call dwnslp_hso(curr_fldir)   ! 1a CHIAMATA
                  end if
              else      !(6sub)
                dr_net(curr_ch)%hso=dr_net(curr_ch)%sso  !per sicurezza forse non serve
                dr_net(dr_pt(curr_fldir)%id_ch)%hso=dr_net(dr_pt(curr_fldir)%id_ch)%hso+1              
                dr_pt(curr_fldir)%A_in=dr_pt(curr_fldir)%A_in+dr_pt(id_dr)%A_in+1_ISP  
                dr_pt(curr_fldir)%ninf=dr_pt(curr_fldir)%ninf-1_ISP 
                if (dr_pt(curr_fldir)%Z >= max_Z) then
                    call dwnslp_hso(curr_fldir)   ! 2a CHIAMATA                   
                end if 
              end if   !(6sub)
           end if  !(6)

           if (dr_net(curr_ch)%sso > dr_net(dr_pt(curr_fldir)%id_ch)%sso) then  !(6bis)
            !upgrading order of the channel with greater length                  
              ! feature point update as the main channel is the current
                dr_net(dr_pt(curr_fldir)%id_ch)%hso=dr_net(dr_pt(curr_fldir)%id_ch)%sso
                dr_pt(curr_fldir)%upl=dr_net(curr_ch)%length
                dr_pt(curr_fldir)%id_ch => dr_net(curr_ch)%id_ch
                dr_pt(curr_fldir)%A_in=dr_pt(curr_fldir)%A_in+dr_pt(id_dr)%A_in+1_ISP 
                dr_pt(curr_fldir)%ninf=dr_pt(curr_fldir)%ninf-1_ISP
                dr_net(curr_ch)%id_ch_out => dr_pt(id_dr)%id_ch 
                if (dr_pt(curr_fldir)%Z >= max_Z) then
                    call dwnslp_hso(curr_fldir)   ! 2a CHIAMATA
                end if                       
           end if !(6bis)

           if (dr_net(curr_ch)%sso < dr_net(dr_pt(curr_fldir)%id_ch)%sso) then !(6ter)
               dr_pt(curr_fldir)%A_in=dr_pt(curr_fldir)%A_in+dr_pt(id_dr)%A_in+1_ISP  
               dr_pt(curr_fldir)%ninf=dr_pt(curr_fldir)%ninf-1_ISP               
            if (dr_pt(curr_fldir)%Z >= max_Z) then
                call dwnslp_hso(curr_fldir)   ! 2a CHIAMATA
            end if
          end if  !(6ter)

        else  ! (5)
            dr_pt(curr_fldir)%upl=dr_net(curr_ch)%length
            dr_pt(curr_fldir)%id_ch => dr_net(curr_ch)%id_ch
            dr_pt(curr_fldir)%A_in=dr_pt(curr_fldir)%A_in+dr_pt(id_dr)%A_in+1_ISP
            dr_pt(curr_fldir)%ninf=dr_pt(curr_fldir)%ninf-1
            dr_net(curr_ch)%id_ch_out => dr_pt(id_dr)%id_ch
            allocate(dr_pt_in(curr_fldir)%inflow(8_ISP))
            dr_pt_in(curr_fldir)%ninf=1_ISP
            dr_pt_in(curr_fldir)%inflow(1_ISP)=dr_pt(id_dr)%id_ch
            if (dr_pt(curr_fldir)%Z >= max_Z) then ! (9)
                call dwnslp_hso(curr_fldir)    ! 3a CHIAMATA
             end if        !(9)
        end if !(5)
       
       else  ! (4) ! (dr_pt(id_dr)%A_in == 0) 
        ! CHANNEL HEAD
        ! new element (channel) in drainage network             
        inet=inet+1 
        if (dr_net(inet)%id_ch == 0_ISP) then     ! (10)       
           dr_net(inet)%id_ch=inet
           dr_pt(id_dr)%id_ch => dr_net(inet)%id_ch        
           dr_net(inet)%nel=2                        
           allocate(dr_net(inet)%id_pnts(2))
           dr_net(inet)%id_pnts(1)%id_pnt => dr_pt(id_dr)%id_pnt
           dr_net(inet)%id_start_pt => id_dr  ! id of the start point               
           dr_net(inet)%id_ch_out => dr_net(inet)%id_ch ! first assignement
           dr_net(inet)%id_pnts(2)%id_pnt => curr_fldir
           dr_net(inet)%id_end_pt => dr_net(inet)%id_pnts(2)%id_pnt ! id of the end point
           dr_net(inet)%length=delta_x*((i_curr-dr_pt(curr_fldir)%i)**2+(j_curr-dr_pt(curr_fldir)%j)**2)**0.5 
           dr_net(inet)%sso=1_ISP
           dr_net(inet)%hso=1_ISP  
           i_mat=i_curr*2-1+(dr_pt(curr_fldir)%i-i_curr)
           j_mat=j_curr*2-1+(dr_pt(curr_fldir)%j-j_curr)  
           mat_id(i_mat,j_mat)%id_pnt => dr_net(inet)%id_ch
           dr_pt_in(id_dr)%ninf=1_ISP
           allocate(dr_pt_in(id_dr)%inflow(8_ISP))
           dr_pt_in(id_dr)%inflow(1)=dr_net(inet)%id_ch    
           if ( dr_pt(curr_fldir)%A_in > 0) then  !(11)          
              dr_pt_in(curr_fldir)%ninf=dr_pt_in(curr_fldir)%ninf+1
              ninf_ch=dr_pt_in(curr_fldir)%ninf
              dr_pt_in(curr_fldir)%inflow(ninf_ch)=dr_net(inet)%id_ch       
            if (dr_net(inet)%sso == dr_net(dr_pt(curr_fldir)%id_ch)%sso) then  !(12)
                    !upgrading order of the channel with greater length
                 if (dr_net(inet)%length > dr_pt(curr_fldir)%upl) then  !(13)
                    ! feature point update as the main channel is the current
                    dr_net(dr_pt(curr_fldir)%id_ch)%hso=dr_net(dr_pt(curr_fldir)%id_ch)%sso
                    dr_net(inet)%hso=dr_net(inet)%hso+1
                    dr_pt(curr_fldir)%upl=dr_net(inet)%length
                    dr_pt(curr_fldir)%id_ch => dr_net(inet)%id_ch
                    dr_pt(curr_fldir)%A_in=dr_pt(curr_fldir)%A_in+dr_pt(id_dr)%A_in+1_ISP 
                    dr_pt(curr_fldir)%ninf=dr_pt(curr_fldir)%ninf-1_ISP                               
                      if (dr_pt(curr_fldir)%Z >= max_Z) then
                         call dwnslp_hso(curr_fldir)   ! 1a CHIAMATA
                      end if
                  else   !(13) 
                    dr_net(inet)%hso=dr_net(inet)%sso  !per sicurezza forse non serve
                    if (dr_net(dr_pt(curr_fldir)%id_ch)%hso == dr_net(dr_pt(curr_fldir)%id_ch)%sso) then
                       dr_net(dr_pt(curr_fldir)%id_ch)%hso=dr_net(dr_pt(curr_fldir)%id_ch)%hso+1  
                    end if
                    dr_pt(curr_fldir)%A_in=dr_pt(curr_fldir)%A_in+dr_pt(id_dr)%A_in+1_ISP  
                    dr_pt(curr_fldir)%ninf=dr_pt(curr_fldir)%ninf-1_ISP  
                    if (dr_pt(curr_fldir)%Z >= max_Z) then
                        call dwnslp_hso(curr_fldir)   ! 2a CHIAMATA
                    end if
                  end if  !(13)
               end if

               if (dr_net(inet)%sso > dr_net(dr_pt(curr_fldir)%id_ch)%sso) then  !(12bis)
                !upgrading order of the channel with greater length                  
                  ! feature point update as the main channel is the current
                    dr_pt(curr_fldir)%upl=dr_net(inet)%length
                    dr_pt(curr_fldir)%id_ch => dr_net(inet)%id_ch
                    dr_pt(curr_fldir)%A_in=dr_pt(curr_fldir)%A_in+dr_pt(id_dr)%A_in+1_ISP 
                    dr_pt(curr_fldir)%ninf=dr_pt(curr_fldir)%ninf-1_ISP  
                    if (dr_pt(curr_fldir)%Z >= max_Z) then
                        call dwnslp_hso(curr_fldir)   ! 2a CHIAMATA
                    end if                     
               end if !(12bis)

               if (dr_net(inet)%sso < dr_net(dr_pt(curr_fldir)%id_ch)%sso) then !(12ter)
                    dr_pt(curr_fldir)%A_in=dr_pt(curr_fldir)%A_in+dr_pt(id_dr)%A_in+1_ISP  
                    dr_pt(curr_fldir)%ninf=dr_pt(curr_fldir)%ninf-1_ISP               
                if (dr_pt(curr_fldir)%Z >= max_Z) then
                    call dwnslp_hso(curr_fldir)   ! 2a CHIAMATA
                end if
              end if  !(12ter)

           else  !(11)
              ! downslope point pointed by curr_fldir never processed
              dr_pt(curr_fldir)%upl=dr_net(inet)%length
              dr_pt(curr_fldir)%id_ch => dr_net(inet)%id_ch
              dr_pt(curr_fldir)%A_in=dr_pt(curr_fldir)%A_in+dr_pt(id_dr)%A_in+1_ISP
              dr_pt(curr_fldir)%ninf=dr_pt(curr_fldir)%ninf-1_ISP
              dr_pt_in(curr_fldir)%ninf=1_ISP
              allocate(dr_pt_in(curr_fldir)%inflow(8_ISP))
              ninf_ch=dr_pt_in(curr_fldir)%ninf            
              dr_pt_in(curr_fldir)%inflow(1_ISP)=dr_net(inet)%id_ch
            if (dr_pt(curr_fldir)%Z >= max_Z) then
                call dwnslp_hso(curr_fldir)    ! 3a CHIAMATA
            end if
           end if  !(11)
        end if !(10)
        end if !(4)
       end if  !(3 bis)
       dr_pt(id_dr)%id_endo=-1_ISP
      end if   !(2)
    end if   !(1)
    

    perc=real(cnt_qoi)/real(n_drpt)
    if (floor(perc*100) >= cnt_perc) then   
       write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
       cnt_perc=cnt_perc+step       
    end if

end do

deallocate(Zarr)
! deallocate(qoi)

n_drnet=inet
write(6,*) 'n_drnet, size(dr_net) = ', n_drnet,size(dr_net)


call cpu_time(finish_time)
elapsed_time=finish_time-start_time
hours=elapsed_time/sph
minutes=mod(elapsed_time, sph)/ms
seconds=mod(minutes*ms, ms)
write(6,'(a,i4,a1,i3,a1,f6.2,a)') ''//achar(27)//'[38;2;10;156;253m elapsed time :', int(hours),'h',int(minutes), &
    'm',seconds,'s'//achar(27)//'[0m'


end subroutine thal_net_hso_length



!-----------------------------------------------------------------------------
!
! DoWN SLoPe Horton Stream Horder
!
! Subroutine to trace dowslope path that spill out from saddles
! of endorheic basins coherent with Horton stream order
! 
!-----------------------------------------------------------------------------

subroutine dwnslp_hso(id_dr_in)

use pnt_net

implicit none

integer (kind=ISP), pointer, intent(IN) :: id_dr_in
integer (kind=ISP), pointer :: id_dr_sub
integer (kind=ISP) :: cnt_el, ninf_ch, dwn
integer (kind=ISP), pointer :: curr_ch, curr_fldir  !, in_ch
integer (kind=ISP) :: i_curr, j_curr, i_mat, j_mat
integer (kind=ISP) :: cnt_taop
!integer (kind=ISP) :: A_max, A_curr, nel_curr, cnt_ninf

id_dr_sub => id_dr_in
dwn=1_ISP  
do while (dwn == 1) 
dwn=0_ISP 
i_curr=dr_pt(id_dr_sub)%i
j_curr=dr_pt(id_dr_sub)%j


if (dr_pt(id_dr_sub)%ninf == 0_ISP .and. dr_pt(id_dr_sub)%id_endo >= 0_ISP) then  ! (1)
  dr_pt(id_dr_sub)%id_endo=-1_ISP 
  if (associated(dr_pt(id_dr_sub)%fldir) .or. associated(dr_pt(id_dr_sub)%fldir_ss)) then  ! (2)   
    if (associated(dr_pt(id_dr_sub)%fldir_ss)) then  !(3)
      curr_fldir => dr_pt(id_dr_sub)%fldir_ss
      ! dr_pt(id_dr_sub)%fldir => dr_pt(id_dr_sub)%fldir_ss   ! aggiunto v3.2   ! commentato  v3.3.5 13/09/2023
   else  !(3)
      curr_fldir => dr_pt(id_dr_sub)%fldir
      dr_pt(id_dr_sub)%fldir_ss => dr_pt(id_dr_sub)%fldir   ! aggiunto v3.3.5 13/09/2023
   end if !(3)

   if (curr_fldir > 0_ISP) then

   ! drainage network    
   if (dr_pt(id_dr_sub)%A_in > 0_ISP) then  ! (4)
    ! channel points
    ! all upslope points are already considered  
    curr_ch => dr_pt(id_dr_sub)%id_ch

    allocate(taop(dr_net(curr_ch)%nel))
    do cnt_taop=1,dr_net(curr_ch)%nel
        taop(cnt_taop)%id_pnt => dr_net(curr_ch)%id_pnts(cnt_taop)%id_pnt        
    end do
    
    dr_net(curr_ch)%nel=dr_net(curr_ch)%nel+1

    cnt_el=dr_net(curr_ch)%nel                                                            
    deallocate(dr_net(curr_ch)%id_pnts)
    allocate(dr_net(curr_ch)%id_pnts(cnt_el))
    do cnt_taop=1,cnt_el-1           
        dr_net(curr_ch)%id_pnts(cnt_taop)%id_pnt => taop(cnt_taop)%id_pnt         
    end do          
    deallocate(taop)
    dr_net(curr_ch)%sso=dr_net(curr_ch)%hso  ! nel main c'è, non so se ci voglia anche qui
    dr_net(curr_ch)%id_pnts(dr_net(curr_ch)%nel)%id_pnt => curr_fldir
    dr_net(curr_ch)%id_end_pt => curr_fldir ! id of the end point
    dr_net(curr_ch)%length=dr_net(curr_ch)%length+delta_x*((i_curr-dr_pt(curr_fldir)%i)**2 &
        +(j_curr-dr_pt(curr_fldir)%j)**2)**0.5
    i_mat=i_curr*2-1+(dr_pt(curr_fldir)%i-i_curr)
    j_mat=j_curr*2-1+(dr_pt(curr_fldir)%j-j_curr)  
    mat_id(i_mat,j_mat)%id_pnt => dr_net(curr_ch)%id_ch

    if ( dr_pt(curr_fldir)%A_in > 0) then !(5)
        ! Questo significa che è già stata elaborata in dr_net_ss e che il valore di upl è stato aggiornato               
        ninf_ch=dr_pt_in(curr_fldir)%ninf     
        dr_pt_in(curr_fldir)%ninf=dr_pt_in(curr_fldir)%ninf+1
        ninf_ch=dr_pt_in(curr_fldir)%ninf
        dr_pt_in(curr_fldir)%inflow(ninf_ch)=dr_net(curr_ch)%id_ch
        if (dr_net(curr_ch)%sso == dr_net(dr_pt(curr_fldir)%id_ch)%sso) then  !(6)
            if (dr_net(curr_ch)%length > dr_pt(curr_fldir)%upl) then  !(6sub)               
                dr_net(dr_pt(curr_fldir)%id_ch)%hso=dr_net(dr_pt(curr_fldir)%id_ch)%sso
                dr_net(curr_ch)%hso=dr_net(curr_ch)%hso+1
                dr_pt(curr_fldir)%upl=dr_net(curr_ch)%length
                dr_pt(curr_fldir)%id_ch => dr_net(curr_ch)%id_ch
                dr_pt(curr_fldir)%A_in=dr_pt(curr_fldir)%A_in+dr_pt(id_dr_sub)%A_in+1_ISP
                dr_pt(curr_fldir)%ninf=dr_pt(curr_fldir)%ninf-1
                dr_net(curr_ch)%id_ch_out => dr_pt(curr_fldir)%id_ch  !dr_pt(id_dr_sub)%id_ch
                if (dr_pt(curr_fldir)%Z >= max_Z) then  !(7)           
                   id_dr_sub => curr_fldir
                   dwn=1
                end if  !(7)            
            else  !(6sub)
                dr_net(curr_ch)%hso=dr_net(curr_ch)%sso  !per sicurezza forse non serve
                dr_net(dr_pt(curr_fldir)%id_ch)%hso=dr_net(dr_pt(curr_fldir)%id_ch)%hso+1   
                dr_pt(curr_fldir)%A_in=dr_pt(curr_fldir)%A_in+dr_pt(id_dr_sub)%A_in+1_ISP
                dr_pt(curr_fldir)%ninf=dr_pt(curr_fldir)%ninf-1_ISP            
                if (dr_pt(curr_fldir)%Z >= max_Z) then
                  id_dr_sub => curr_fldir
                  dwn=1
                end if
            end if !(6sub)
        end if !(6)

        if (dr_net(curr_ch)%sso > dr_net(dr_pt(curr_fldir)%id_ch)%sso) then  !(6bis)
            !upgrading order of the channel with greater length                  
              ! feature point update as the main channel is the current               
                dr_net(dr_pt(curr_fldir)%id_ch)%hso=dr_net(dr_pt(curr_fldir)%id_ch)%sso
                dr_pt(curr_fldir)%upl=dr_net(curr_ch)%length
                dr_pt(curr_fldir)%id_ch => dr_net(curr_ch)%id_ch
                dr_pt(curr_fldir)%A_in=dr_pt(curr_fldir)%A_in+dr_pt(id_dr_sub)%A_in+1_ISP 
                dr_pt(curr_fldir)%ninf=dr_pt(curr_fldir)%ninf-1_ISP
                dr_net(curr_ch)%id_ch_out => dr_pt(id_dr_sub)%id_ch 
                if (dr_pt(curr_fldir)%Z >= max_Z) then
                  id_dr_sub => curr_fldir
                  dwn=1           
                end if                       
           end if !(6bis)

        if (dr_net(curr_ch)%sso < dr_net(dr_pt(curr_fldir)%id_ch)%sso) then !(6ter)
            dr_pt(curr_fldir)%A_in=dr_pt(curr_fldir)%A_in+dr_pt(id_dr_sub)%A_in+1_ISP  
            dr_pt(curr_fldir)%ninf=dr_pt(curr_fldir)%ninf-1_ISP               
         if (dr_pt(curr_fldir)%Z >= max_Z) then
             id_dr_sub => curr_fldir
             dwn=1
         end if
       end if  !(6ter)



    else  !(5)
        dr_pt(curr_fldir)%upl=dr_net(curr_ch)%length
        dr_pt(curr_fldir)%id_ch => dr_net(curr_ch)%id_ch        
        dr_pt(curr_fldir)%A_in=dr_pt(curr_fldir)%A_in+dr_pt(id_dr_sub)%A_in+1_ISP
        dr_pt(curr_fldir)%ninf=dr_pt(curr_fldir)%ninf-1
        dr_net(curr_ch)%id_ch_out => dr_pt(curr_fldir)%id_ch  !dr_pt(id_dr_sub)%id_ch
        ! non è già stato elaborato allora  alloco dr_pt_in
        dr_pt_in(curr_fldir)%ninf=1_ISP
        ninf_ch=dr_pt_in(curr_fldir)%ninf   ! forse si può commentare pare non serva
        allocate(dr_pt_in(curr_fldir)%inflow(8))
        dr_pt_in(curr_fldir)%inflow(1)=dr_net(curr_ch)%id_ch
        if (dr_pt(curr_fldir)%Z >= max_Z) then
            id_dr_sub => curr_fldir
            dwn=1
         end if        
    end if !(5)
   end if
   end if
end if
end if
end do

end subroutine dwnslp_hso