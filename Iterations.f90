    !Итерации
    subroutine solve_iterations(tau,repeat_flag)
    use variables
    use functions
    implicit none
    ! Входные параметры
    logical, intent(inout) :: repeat_flag
    real(dp), intent(inout) :: tau
    ! Выходные параметры - передаются через module
    !Локальные переменные
    integer :: k, j
    real(dp) :: error_ne, error_ni
    real(dp) :: n_e_m(0:M), n_i_m(0:M), E_r_m(0:M-1)
    real(dp) :: n_e_im(0:M), n_i_im(0:M), E_r_im(0:M-1)
    real(dp) :: n_e_m1(0:M), n_i_m1(0:M), E_r_m1(0:M-1)
    real(dp) :: phi_m(0:M)
    real(dp) :: j_e_m(0:M-1), j_i_m(0:M-1), j_tot_m(0:M-1)
    real(dp) :: max_error_e, max_error_i, ne_max, ni_max
    real(dp) :: V_plasm_m, I_circ_m
	     	
    n_e_m = n_e_i
    n_i_m = n_i_i
    E_r_m = E_r_i
    phi_m = phi
    I_circ_m = I_circ
    V_plasm_m = V_plasm
		
    do k = 1, iter
        max_error_e = 0.0_dp; max_error_i = 0.0_dp
        do j = 0, M - 1 
            n_i_im(j) = sigma * n_i_m(j) + sigm1 * n_i_i(j)
            E_r_im(j) = sigma * E_r_m(j) + sigm1 * E_r_i(j)
        end do
        n_i_im(M) = sigma * n_i_m(M) + sigm1 * n_i_i(M)
        call solve_electron_continuity(tau,n_e_m1,n_i_im,E_r_im) 
        do j = 0, M
            error_ne = abs(n_e_m1(j) - n_e_m(j))
            max_error_e= max(error_ne, max_error_e)
            n_e_im(j) = sigma * n_e_m1(j) + sigm1 * n_e_i(j)        
        end do
        ne_max = maxval(abs(n_e_m))
        max_error_e = max_error_e/ne_max
        call solve_ion_continuity(tau,n_i_m1, n_e_im, E_r_im)
        ni_max = maxval(abs(n_i_m))
        do j = 0, M
            error_ni = abs(n_i_m1(j) - n_i_m(j))
            max_error_i = max(error_ni, max_error_i)
        end do
        max_error_i = max_error_i/ni_max
        call solve_poisson(n_e_m1, n_i_m1, E_r_m1, phi_m, V_plasm_m)
        
        call compute_currents(tau, n_e_m1, n_i_m1, E_r_m1, I_circ_m, j_tot_m, j_e_m, j_i_m)
        V_plasm_m = V_bat - I_circ_m * R
        
		do j = 0, M-1
            n_e_m(j) = n_e_m1(j)
            n_i_m(j) = n_i_m1(j)
            E_r_m(j) = E_r_m1(j)
        end do
        n_e_m(M) = n_e_m1(M)
        n_i_m(M) = n_i_m1(M)
		  
        if (max_error_e + max_error_i < tol) then
            n_e_final = n_e_m1
            n_i_final = n_i_m1
            E_r_final = E_r_m1
            phi = phi_m
            j_tot = j_tot_m
            j_e = j_e_m
            j_i = j_i_m
            V_plasm = V_plasm_m
            I_circ = I_circ_m
                        
            if (k<=k_maxit) tau = tau*1.1_dp
            repeat_flag = .false.
            return
        end if
    end do
    tau = tau/2.0_dp
    repeat_flag = .true.
    end subroutine solve_iterations
