program concentration
    use variables
    use functions
    implicit none
    integer :: k, step_count, t_counter, k_c
    integer, parameter :: T_count = 50
    real(dp) :: tau, h
    real(dp) :: delta
    real(dp) :: t_max,t,t0,dt
    real(dp) :: t_out(0:T_count)
    logical :: repeat_flag
    
    ch_nt0 = '_Data\'
    ch = char(9)
    
    k_maxit = 3; iter = 8; tol = 1.0E-6_dp 
    sigma = 0.5_dp
    sigm1 = 1.0_dp - sigma
    
    ! Ввод параметров
    M = 101     !fav
    print *, 'Enter the number of intervals M. Now M = ',M     !fav
    read *, M
    L = 1.5_dp     !fav
    print *, 'Enter length. Now L = ', L,' cm'    !fav
    read *, L; L = L/100.0_dp
    delta = 0.1_dp    
    print *, 'Enter the DELTA thickening parameter. Now delta = ',delta     !fav
    read *, delta
    V_bat = 5.0_dp
    print *, 'Enter battery voltage V_bat (V). Now V_bat = 5 V'
	read *, V_bat
	R = 100.0_dp
	print *, 'Enter external resistance R (Om). Now R = 100 Om'
	read *, R
	S = 1.0_dp
	print *, 'Enter electrode area S (cm^2). Now S = 1 cm^2'
	read *, S; S = S / 1.0e4_dp
    
    
! Выделение памяти
    allocate(r_k(0:M));         allocate(r_half_k(0:M-1))
    allocate(h_k(0:M-1));       allocate(h_half_k(1:M-1))
    allocate(n_e_i(0:M));       allocate(n_i_i(0:M))
    allocate(E_r_i(0:M-1));     allocate(n_e_final(0:M))
    allocate(n_i_final(0:M));   allocate(E_r_final(0:M-1))
    allocate(phi(0:M));			allocate(q_ion(0:M))
    allocate(j_tot(0:M-1)); allocate(j_e(0:M-1)); allocate(j_i(0:M-1))
    !Значения коэффициентов     
    N = p/(k_b*T_gas)
    rho = p * mu / (8.31_dp * T_gas)
    print *, 'N = ', N
    
	D_e = 0.12_dp
	k_e = 4.5_dp
    k_i = 2.09_dp*1.0d-4
	D_i = k_i*(k_b*T_gas/e)
	
	beta_ei = 7.0e-13_dp
	
	ne0 = 0.0_dp!sqrt(Q(0.0_dp)/beta_ei)
	T_e = e * D_e / (k_e * k_b)
	
	v_e = sqrt(8 * k_b * T_e / (pi * m_e))
	v_i = sqrt(8 * 8.31 * T_gas / (pi * mu))
    
    print *, 'ne0 = ', ne0
    print *, 'k_i,D_i = ', k_i, D_i 
    print *, 'k_e,D_e = ', k_e, D_e
    print *, 'b_ei = ', beta_ei
    print *, 'Press any button to begin'
    READ (*,*)
!
!
! Генерация основной сетки
    r_k(0) = 0.0_dp
    r_k(M) = L
    k_c = (M + 1) / 2 
    if(delta == 0) then
        h = L / (2 * k_c)
    else
        h = (delta * L / 2) / ((1.0_dp + delta)**k_c - 1.0_dp)
    end if
    do k = 0, M / 2 - 1
		h_k(k) = h * (1.0_dp + delta)**k
		h_k(M - k - 1) = h_k(k)
        r_k(k+1) = r_k(k) + h_k(k)
        r_k(M - k - 1) = r_k(M - k) - h_k(M - k - 1)
    end do
    h_k(M / 2) = r_k(M / 2 + 1) - r_k(M / 2)
    do k = 0, M-1
		r_half_k(k) = (r_k(k) + r_k(k+1)) / 2.0_dp
    end do
    do k = 1, M-1
        h_half_k(k) = (h_k(k-1) + h_k(k)) / 2.0_dp
    end do
!	
! Вывод результатов
    print *, '========================================'
    print *, Q(0.0_dp), Q(L)
    print *, 'Grid parameters:'
    print *, 'M =', M
    print *, 'L =', L
    print *, 'delta =', delta
    print *, 'Initial step h =', h
    print *, 'Examination: r(M) =', r_k(M), 'must be =', L
    print *, 'Min step h_k:', minval(h_k)
    if (minval(h_k) < 1.0e-30) then
        print *, 'ATTENTION: very small step!'
    end if
    print *, '========================================'
	
	do k = 0, M
		q_ion(k) = Q(r_k(k))
	end do
	
    !Заполняем массив t_out
    t_max = 1.0e-3_dp
    dt =  10.0_dp ** 0.1_dp            !fav
    t0 = t_max / dt**T_count            !fav
    t_out(0) = t0
    do k = 1, T_count
        t_out(k) = t_out(k-1) * dt                      
    end do
    tau = minval(h_k**2/(4.0_dp*D_e))
    
    !Инициализация параметров
    t = 0
    step_count = 0
    t_counter = 0
    
    n_e_i = ne0
    n_i_i = ne0
    E_r_i = V_bat / L
    do k = 0, M
		phi(k) = V_bat * (1 - r_k(k) / L)
    end do
    I_circ = 0.0_dp
    j_tot = 0.0_dp
    j_e = 0.0_dp
    j_i = 0.0_dp
    V_plasm = V_bat
           
    call show_parameters(t_counter, t)
    
    do while(t < t_max)
        repeat_flag = .false.
        step_count = step_count + 1

        if (mod(step_count, 10000) == 0) then
            print *, 'Step:', step_count, 't =', t, 'tau =', tau 
        end if
        call solve_iterations(tau,repeat_flag)
        do while(repeat_flag .eqv. .true.)
            call solve_iterations(tau,repeat_flag)
        end do
        
        n_e_i = n_e_final
        n_i_i = n_i_final
        E_r_i = E_r_final
        
        t = t + tau
          
        if (t >= t_out(t_counter)) then
            call show_parameters(t_counter, t)
        end if
    end do


    print *, '========================================'
    do k = 0, M, M  !fav
       print *, 'Electron concentration n_e =', n_e_i(k), ' 1/m^3'
    end do
    do k = 0, M, M  !fav
       print *, 'Ion concentration n_i =', n_i_i(k), ' 1/m^3'
    end do
    do k = 0, M-1, M-1  !fav
       print *, 'Field E_r = ', E_r_i(k), ' V/m'
    end do
    deallocate(r_k, r_half_k, h_k, h_half_k, n_e_i, n_i_i, &
               E_r_i, n_e_final, n_i_final, E_r_final, phi)
end program concentration
