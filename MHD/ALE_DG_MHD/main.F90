module mhd_ale_mod
  implicit none
  integer, parameter :: dp   = kind(1.0d0)
  integer, parameter :: NDOF = 5
  real(dp), parameter :: PI    = 3.14159265358979323846_dp
  real(dp) :: GAMMA = 5.0_dp / 3.0_dp

  character(len=32) :: case_name = 'vortex'

  ! Grid & domain
  integer  :: nx, ny, ncell, nface
  real(dp) :: xmin, xmax, ymin, ymax, Lx, Ly, dx_cell, dy_cell
  real(dp), allocatable :: xc(:), yc(:), vol(:), vol0(:)

  ! 2x2 Gauss-Legendre quadrature per cell
  integer, parameter :: NQ = 4
  real(dp), allocatable :: qx(:,:), qy(:,:), qw(:,:)

  ! Faces (interior + periodic)
  integer,  allocatable :: f_c1(:), f_c2(:)
  logical,  allocatable :: f_is_per(:)
  real(dp), allocatable :: f_len(:), f_nx(:), f_ny(:), f_x(:), f_y(:)

  ! Conserved hydro variables: (rho, mx, my, E)
  real(dp), allocatable :: U(:,:)
  ! 5-DOF locally-solenoidal DG magnetic coefficients
  real(dp), allocatable :: a_mag(:,:)
  ! Cell mass matrices
  real(dp), allocatable :: M_cell(:,:,:)

contains

  !=============================================================================
  ! 1. 5-DOF locally-solenoidal P1 basis & curl
  !=============================================================================
  pure subroutine eval_basis(x, y, x0, y0, phi)
    real(dp), intent(in)  :: x, y, x0, y0
    real(dp), intent(out) :: phi(2, NDOF)
    real(dp) :: rx, ry

    rx = x - x0
    ry = y - y0

    phi(:, 1) = [1.0_dp,  0.0_dp]
    phi(:, 2) = [0.0_dp,  1.0_dp]
    phi(:, 3) = [0.0_dp,  rx    ]
    phi(:, 4) = [ry,      0.0_dp]
    phi(:, 5) = [rx,     -ry    ]
  end subroutine eval_basis

  pure subroutine eval_basis_curl(curl_phi)
    ! Returns (dphix/dy - dphiy/dx) for each basis mode
    real(dp), intent(out) :: curl_phi(NDOF)

    curl_phi(1) =  0.0_dp
    curl_phi(2) =  0.0_dp
    curl_phi(3) = -1.0_dp
    curl_phi(4) =  1.0_dp
    curl_phi(5) =  0.0_dp
  end subroutine eval_basis_curl

  !=============================================================================
  ! 2. Exact 2D Smooth MHD Vortex (Balsara 2004)
  !=============================================================================
  pure subroutine exact_vortex(x, y, t, rho, ux, uy, p, Bx, By)
    real(dp), intent(in)  :: x, y, t
    real(dp), intent(out) :: rho, ux, uy, p, Bx, By
    real(dp), parameter :: kappa = 1.0_dp / (2.0_dp * PI)
    real(dp), parameter :: mu    = 1.0_dp / (2.0_dp * PI)
    real(dp) :: rx, ry, r2, ef

    ! Periodic wrap of relative position to [-Lx/2, Lx/2] x [-Ly/2, Ly/2]
    rx = modulo((x - t) - xmin, Lx) + xmin
    ry = modulo((y - t) - ymin, Ly) + ymin
    r2 = rx*rx + ry*ry
    ef = exp(0.5_dp * (1.0_dp - r2))

    rho = 1.0_dp
    ux  = 1.0_dp - kappa * ry * ef
    uy  = 1.0_dp + kappa * rx * ef
    Bx  =        - mu    * ry * ef
    By  =        + mu    * rx * ef
    p   = 1.0_dp + 0.5_dp * (mu*mu*(1.0_dp - r2) - kappa*kappa) * exp(1.0_dp - r2)
  end subroutine exact_vortex


  !=============================================================================
  ! 3. Mesh, quadrature, mass matrices
  !=============================================================================
  subroutine init_mesh(nx_in, ny_in, xmin_in, xmax_in, ymin_in, ymax_in)
    integer,  intent(in) :: nx_in, ny_in
    real(dp), intent(in) :: xmin_in, xmax_in, ymin_in, ymax_in
    integer  :: i, j, c, f, q, m, n, c1, c2
    real(dp) :: gp(2)

    nx    = nx_in
    ny    = ny_in
    ncell = nx * ny
    xmin  = xmin_in; xmax = xmax_in; Lx = xmax - xmin
    ymin  = ymin_in; ymax = ymax_in; Ly = ymax - ymin
    dx_cell = Lx / real(nx, dp)
    dy_cell = Ly / real(ny, dp)

    if (allocated(xc))     deallocate(xc)
    if (allocated(yc))     deallocate(yc)
    if (allocated(vol))    deallocate(vol)
    if (allocated(vol0))   deallocate(vol0)
    if (allocated(qx))     deallocate(qx)
    if (allocated(qy))     deallocate(qy)
    if (allocated(qw))     deallocate(qw)
    if (allocated(U))      deallocate(U)
    if (allocated(a_mag))  deallocate(a_mag)
    if (allocated(M_cell)) deallocate(M_cell)
    if (allocated(f_c1))   deallocate(f_c1)
    if (allocated(f_c2))   deallocate(f_c2)
    if (allocated(f_is_per)) deallocate(f_is_per)
    if (allocated(f_len))  deallocate(f_len)
    if (allocated(f_nx))   deallocate(f_nx)
    if (allocated(f_ny))   deallocate(f_ny)
    if (allocated(f_x))    deallocate(f_x)
    if (allocated(f_y))    deallocate(f_y)

    allocate(xc(ncell), yc(ncell), vol(ncell), vol0(ncell))
    allocate(qx(NQ, ncell), qy(NQ, ncell), qw(NQ, ncell))
    allocate(U(4, ncell), a_mag(NDOF, ncell), M_cell(NDOF, NDOF, ncell))

    gp = [-1.0_dp / sqrt(3.0_dp), 1.0_dp / sqrt(3.0_dp)]

    do j = 1, ny
      do i = 1, nx
        c = (j - 1) * nx + i
        xc(c)   = xmin + (real(i, dp) - 0.5_dp) * dx_cell
        yc(c)   = ymin + (real(j, dp) - 0.5_dp) * dy_cell
        vol(c)  = dx_cell * dy_cell
        vol0(c) = vol(c)

        q = 0
        do m = 1, 2
          do n = 1, 2
            q = q + 1
            qx(q, c) = xc(c) + 0.5_dp * dx_cell * gp(m)
            qy(q, c) = yc(c) + 0.5_dp * dy_cell * gp(n)
            qw(q, c) = 0.25_dp * vol(c)
          end do
        end do
      end do
    end do

    ! Build faces: interior faces once; periodic boundary faces twice (only updating c1)
    nface = (nx - 1)*ny + nx*(ny - 1) + 2*ny + 2*nx
    allocate(f_c1(nface), f_c2(nface), f_is_per(nface))
    allocate(f_len(nface), f_nx(nface), f_ny(nface), f_x(nface), f_y(nface))

    f = 0
    ! Interior vertical faces
    do j = 1, ny
      do i = 1, nx - 1
        f = f + 1
        c1 = (j - 1)*nx + i
        c2 = (j - 1)*nx + (i + 1)
        f_c1(f) = c1; f_c2(f) = c2; f_is_per(f) = .false.
        f_len(f) = dy_cell; f_nx(f) = 1.0_dp; f_ny(f) = 0.0_dp
        f_x(f) = xc(c1) + 0.5_dp * dx_cell; f_y(f) = yc(c1)
      end do
    end do
    ! Interior horizontal faces
    do j = 1, ny - 1
      do i = 1, nx
        f = f + 1
        c1 = (j - 1)*nx + i
        c2 = j*nx + i
        f_c1(f) = c1; f_c2(f) = c2; f_is_per(f) = .false.
        f_len(f) = dx_cell; f_nx(f) = 0.0_dp; f_ny(f) = 1.0_dp
        f_x(f) = xc(c1); f_y(f) = yc(c1) + 0.5_dp * dy_cell
      end do
    end do
    ! Periodic x-faces (right & left)
    do j = 1, ny
      f = f + 1
      c1 = (j - 1)*nx + nx; c2 = (j - 1)*nx + 1
      f_c1(f) = c1; f_c2(f) = c2; f_is_per(f) = .true.
      f_len(f) = dy_cell; f_nx(f) = 1.0_dp; f_ny(f) = 0.0_dp
      f_x(f) = xmax; f_y(f) = yc(c1)

      f = f + 1
      c1 = (j - 1)*nx + 1; c2 = (j - 1)*nx + nx
      f_c1(f) = c1; f_c2(f) = c2; f_is_per(f) = .true.
      f_len(f) = dy_cell; f_nx(f) = -1.0_dp; f_ny(f) = 0.0_dp
      f_x(f) = xmin; f_y(f) = yc(c1)
    end do
    ! Periodic y-faces (top & bottom)
    do i = 1, nx
      f = f + 1
      c1 = (ny - 1)*nx + i; c2 = i
      f_c1(f) = c1; f_c2(f) = c2; f_is_per(f) = .true.
      f_len(f) = dx_cell; f_nx(f) = 0.0_dp; f_ny(f) = 1.0_dp
      f_x(f) = xc(c1); f_y(f) = ymax

      f = f + 1
      c1 = i; c2 = (ny - 1)*nx + i
      f_c1(f) = c1; f_c2(f) = c2; f_is_per(f) = .true.
      f_len(f) = dx_cell; f_nx(f) = 0.0_dp; f_ny(f) = -1.0_dp
      f_x(f) = xc(c1); f_y(f) = ymin
    end do

    ! Assemble diagonal mass matrix (Cartesian quads)
    M_cell = 0.0_dp
    do c = 1, ncell
      do q = 1, NQ
        block
          real(dp) :: phi(2, NDOF)
          integer  :: mm, nn
          call eval_basis(qx(q, c), qy(q, c), xc(c), yc(c), phi)
          do mm = 1, NDOF
            do nn = 1, NDOF
              M_cell(mm, nn, c) = M_cell(mm, nn, c) + qw(q, c) * (phi(1, mm)*phi(1, nn) + phi(2, mm)*phi(2, nn))
            end do
          end do
        end block
      end do
    end do
  end subroutine init_mesh

  !=============================================================================
  ! 4. Initial conditions
  !=============================================================================
  pure subroutine case_initial_state(x, y, t, rho, ux, uy, p, Bx, By)
    real(dp), intent(in)  :: x, y, t
    real(dp), intent(out) :: rho, ux, uy, p, Bx, By
    real(dp) :: rx, ry, r, f_taper, r0, r1, u0
    real(dp) :: B0

    select case (trim(case_name))
    case ('vortex')
      call exact_vortex(x, y, t, rho, ux, uy, p, Bx, By)

    case ('orszag_tang', 'ot')
      ! Orszag-Tang vortex (periodic [0,1]^2), gamma=5/3
      rho = GAMMA * GAMMA / (4.0_dp * PI)
      p   = GAMMA / (4.0_dp * PI)
      ux  = -sin(2.0_dp * PI * y)
      uy  =  sin(2.0_dp * PI * x)
      Bx  = -sin(2.0_dp * PI * y)
      By  =  sin(4.0_dp * PI * x)

    case ('rotor')
      ! MHD rotor (Balsara & Spicer 1999), periodic [0,1]^2
      r0 = 0.1_dp
      r1 = 0.115_dp
      u0 = 2.0_dp
      rx = x - 0.5_dp
      ry = y - 0.5_dp
      r  = sqrt(rx*rx + ry*ry)

      if (r <= r0) then
        f_taper = 1.0_dp
      else if (r >= r1) then
        f_taper = 0.0_dp
      else
        f_taper = (r1 - r) / (r1 - r0)
      end if

      rho = 1.0_dp + 9.0_dp * f_taper
      ux  = -u0 * f_taper * ry / r0
      uy  =  u0 * f_taper * rx / r0
      p   = 1.0_dp
      B0  = 5.0_dp / sqrt(4.0_dp * PI)
      Bx  = B0
      By  = 0.0_dp

    case ('blast')
      ! Cylindrical MHD blast wave (Balsara & Spicer), periodic [0,1]^2
      rx = x - 0.5_dp
      ry = y - 0.5_dp
      r  = sqrt(rx*rx + ry*ry)
      rho = 1.0_dp
      ux  = 0.0_dp
      uy  = 0.0_dp
      B0  = 100.0_dp / sqrt(4.0_dp * PI)
      Bx  = B0
      By  = 0.0_dp
      if (r <= 0.1_dp) then
        p = 1000.0_dp
      else if (r >= 0.115_dp) then
        p = 0.1_dp
      else
        ! Smooth taper to avoid a sharp discontinuity at cell scale
        f_taper = (0.115_dp - r) / (0.115_dp - 0.1_dp)
        p = 0.1_dp + 999.9_dp * f_taper
      end if

    case default
      call exact_vortex(x, y, t, rho, ux, uy, p, Bx, By)
    end select
  end subroutine case_initial_state

  subroutine project_initial_condition()
    integer  :: c, q, m
    real(dp) :: xq, yq, phi(2, NDOF)
    real(dp) :: rho, ux, uy, p, Bx, By, rhs_b(NDOF)

    U     = 0.0_dp
    a_mag = 0.0_dp

    do c = 1, ncell
      rhs_b = 0.0_dp
      do q = 1, NQ
        xq = qx(q, c); yq = qy(q, c)
        call eval_basis(xq, yq, xc(c), yc(c), phi)
        call case_initial_state(xq, yq, 0.0_dp, rho, ux, uy, p, Bx, By)

        do m = 1, NDOF
          rhs_b(m) = rhs_b(m) + qw(q, c) * (Bx*phi(1, m) + By*phi(2, m))
        end do

        U(1, c) = U(1, c) + (qw(q, c) / vol(c)) * rho
        U(2, c) = U(2, c) + (qw(q, c) / vol(c)) * (rho * ux)
        U(3, c) = U(3, c) + (qw(q, c) / vol(c)) * (rho * uy)
        U(4, c) = U(4, c) + (qw(q, c) / vol(c)) * (p / (GAMMA - 1.0_dp) + 0.5_dp*rho*(ux*ux + uy*uy) + 0.5_dp*(Bx*Bx + By*By))
      end do

      ! Mass matrix is diagonal on Cartesian quads
      do m = 1, NDOF
        a_mag(m, c) = rhs_b(m) / M_cell(m, m, c)
      end do
    end do
  end subroutine project_initial_condition

  subroutine init_case(case_in, nx_in, ny_in)
    character(len=*), intent(in) :: case_in
    integer,          intent(in) :: nx_in, ny_in

    case_name = trim(case_in)

    select case (trim(case_name))
    case ('vortex')
      GAMMA = 5.0_dp / 3.0_dp
      call init_mesh(nx_in, ny_in, -5.0_dp, 5.0_dp, -5.0_dp, 5.0_dp)
    case ('orszag_tang', 'ot')
      GAMMA = 5.0_dp / 3.0_dp
      call init_mesh(nx_in, ny_in, 0.0_dp, 1.0_dp, 0.0_dp, 1.0_dp)
    case ('rotor')
      GAMMA = 1.4_dp
      call init_mesh(nx_in, ny_in, 0.0_dp, 1.0_dp, 0.0_dp, 1.0_dp)
    case ('blast')
      GAMMA = 1.4_dp
      call init_mesh(nx_in, ny_in, 0.0_dp, 1.0_dp, 0.0_dp, 1.0_dp)
    case default
      write(*, '(A)') 'Unknown case "' // trim(case_name) // '", defaulting to vortex.'
      case_name = 'vortex'
      GAMMA = 5.0_dp / 3.0_dp
      call init_mesh(nx_in, ny_in, -5.0_dp, 5.0_dp, -5.0_dp, 5.0_dp)
    end select

    call project_initial_condition()
  end subroutine init_case
  !=============================================================================
  ! 4. Primitive & fast magnetosonic speed helper (FPE-safe)
  !=============================================================================
  pure subroutine get_prim_and_cf(Uc, Bc, rho, ux, uy, p, cf)
    real(dp), intent(in)  :: Uc(4), Bc(2)
    real(dp), intent(out) :: rho, ux, uy, p, cf
    real(dp) :: ke, me, cs2, ca2

    rho = max(Uc(1), 1.0e-12_dp)
    ux  = Uc(2) / rho
    uy  = Uc(3) / rho
    ke  = 0.5_dp * rho * (ux*ux + uy*uy)
    me  = 0.5_dp * (Bc(1)*Bc(1) + Bc(2)*Bc(2))
    p   = max((GAMMA - 1.0_dp) * (Uc(4) - ke - me), 1.0e-12_dp)
    cs2 = GAMMA * p / rho
    ca2 = (Bc(1)*Bc(1) + Bc(2)*Bc(2)) / rho
    cf  = sqrt(max(0.0_dp, cs2 + ca2))
  end subroutine get_prim_and_cf

  !=============================================================================
  ! 5. Implicit magnetic operator A(a_trial) = M*a_trial + theta*dt*(Vol + Face)
  !=============================================================================
  subroutine apply_A_mag(dt, theta, wx_q, wy_q, f_wx, f_wy, f_alpha, a_trial, out_a)
    real(dp), intent(in)  :: dt, theta
    real(dp), intent(in)  :: wx_q(NQ, ncell), wy_q(NQ, ncell)
    real(dp), intent(in)  :: f_wx(nface), f_wy(nface), f_alpha(nface)
    real(dp), intent(in)  :: a_trial(NDOF, ncell)
    real(dp), intent(out) :: out_a(NDOF, ncell)

    integer  :: c, f, q, m, c1, c2
    real(dp) :: phi1(2, NDOF), phi2(2, NDOF), phi_q(2, NDOF), curl_phi(NDOF)
    real(dp) :: B1(2), B2(2), B_q(2), F1(2), F2(2), Fnum(2)
    real(dp) :: x2, y2, wn, Bn1, Bn2, Ez, coeff

    out_a = 0.0_dp
    call eval_basis_curl(curl_phi)

    ! (a) Mass term + DG volume integral:
    !     -int_K F : grad(phi) dV = +int_K (wx*By - wy*Bx)*(dphix/dy - dphiy/dx) dV
    do c = 1, ncell
      out_a(:, c) = matmul(M_cell(:, :, c), a_trial(:, c))

      do q = 1, NQ
        call eval_basis(qx(q, c), qy(q, c), xc(c), yc(c), phi_q)
        B_q(1) = dot_product(phi_q(1, :), a_trial(:, c))
        B_q(2) = dot_product(phi_q(2, :), a_trial(:, c))

        Ez    = wx_q(q, c) * B_q(2) - wy_q(q, c) * B_q(1)
        coeff = theta * dt * qw(q, c) * Ez

        do m = 1, NDOF
          out_a(m, c) = out_a(m, c) + coeff * curl_phi(m)
        end do
      end do
    end do

    ! (b) Face-flux term: +theta*dt * int_dK Fnum . phi ds
    do f = 1, nface
      c1 = f_c1(f)
      c2 = f_c2(f)

      call eval_basis(f_x(f), f_y(f), xc(c1), yc(c1), phi1)
      B1(1) = dot_product(phi1(1, :), a_trial(:, c1))
      B1(2) = dot_product(phi1(2, :), a_trial(:, c1))

      ! Shift periodic neighbor evaluation point onto c2's matching face
      x2 = f_x(f); y2 = f_y(f)
      if (f_is_per(f)) then
        if (abs(f_nx(f)) > 0.5_dp) x2 = x2 - f_nx(f) * Lx
        if (abs(f_ny(f)) > 0.5_dp) y2 = y2 - f_ny(f) * Ly
      end if

      call eval_basis(x2, y2, xc(c2), yc(c2), phi2)
      B2(1) = dot_product(phi2(1, :), a_trial(:, c2))
      B2(2) = dot_product(phi2(2, :), a_trial(:, c2))

      wn  = f_wx(f) * f_nx(f) + f_wy(f) * f_ny(f)
      Bn1 = B1(1)   * f_nx(f) + B1(2)   * f_ny(f)
      Bn2 = B2(1)   * f_nx(f) + B2(2)   * f_ny(f)

      F1(1) = wn * B1(1) - Bn1 * f_wx(f)
      F1(2) = wn * B1(2) - Bn1 * f_wy(f)
      F2(1) = wn * B2(1) - Bn2 * f_wx(f)
      F2(2) = wn * B2(2) - Bn2 * f_wy(f)

      Fnum = 0.5_dp * (F1 + F2) - 0.5_dp * f_alpha(f) * (B2 - B1)

      coeff = theta * dt * f_len(f)
      do m = 1, NDOF
        out_a(m, c1) = out_a(m, c1) + coeff * (Fnum(1)*phi1(1, m) + Fnum(2)*phi1(2, m))
      end do
      if (.not. f_is_per(f)) then
        do m = 1, NDOF
          out_a(m, c2) = out_a(m, c2) - coeff * (Fnum(1)*phi2(1, m) + Fnum(2)*phi2(2, m))
        end do
      end if
    end do
  end subroutine apply_A_mag

  !=============================================================================
  ! 6. Hardened BiCGStab implicit magnetic solver
  !=============================================================================
  subroutine solve_implicit_magnetic(dt, theta, wx_q, wy_q, f_wx, f_wy, f_alpha, a_n, a_new)
    real(dp), intent(in)    :: dt, theta
    real(dp), intent(in)    :: wx_q(NQ, ncell), wy_q(NQ, ncell)
    real(dp), intent(in)    :: f_wx(nface), f_wy(nface), f_alpha(nface)
    real(dp), intent(in)    :: a_n(NDOF, ncell)
    real(dp), intent(inout) :: a_new(NDOF, ncell)

    real(dp), parameter :: tol     = 1.0e-10_dp
    real(dp), parameter :: eps_div = 1.0e-30_dp
    integer,  parameter :: max_it  = 200

    real(dp) :: rhs(NDOF, ncell), Ax(NDOF, ncell)
    real(dp) :: r(NDOF, ncell), r0(NDOF, ncell)
    real(dp) :: p(NDOF, ncell), v(NDOF, ncell)
    real(dp) :: s(NDOF, ncell), t(NDOF, ncell)
    real(dp) :: phi_q(2, NDOF), phi1(2, NDOF), phi2(2, NDOF), curl_phi(NDOF)
    real(dp) :: B_q(2), B1(2), B2(2), F1(2), F2(2), Fnum(2)
    real(dp) :: x2, y2, wn, Bn1, Bn2, Ez, coeff, exp_wt
    real(dp) :: rhs_norm, r0_norm, r_norm, s_norm
    real(dp) :: rho_old, rho_new, alpha, omega, beta, r0_dot_v, t_dot_t
    integer  :: it, c, q, m, f, c1, c2

    ! Build RHS: M*a_n - (1 - theta)*dt*(Vol_n + Face_n)
    rhs    = 0.0_dp
    exp_wt = 1.0_dp - theta
    call eval_basis_curl(curl_phi)

    do c = 1, ncell
      rhs(:, c) = matmul(M_cell(:, :, c), a_n(:, c))
      if (exp_wt > 0.0_dp) then
        do q = 1, NQ
          call eval_basis(qx(q, c), qy(q, c), xc(c), yc(c), phi_q)
          B_q(1) = dot_product(phi_q(1, :), a_n(:, c))
          B_q(2) = dot_product(phi_q(2, :), a_n(:, c))
          Ez    = wx_q(q, c) * B_q(2) - wy_q(q, c) * B_q(1)
          coeff = -exp_wt * dt * qw(q, c) * Ez
          do m = 1, NDOF
            rhs(m, c) = rhs(m, c) + coeff * curl_phi(m)
          end do
        end do
      end if
    end do

    if (exp_wt > 0.0_dp) then
      do f = 1, nface
        c1 = f_c1(f); c2 = f_c2(f)
        call eval_basis(f_x(f), f_y(f), xc(c1), yc(c1), phi1)
        B1(1) = dot_product(phi1(1, :), a_n(:, c1))
        B1(2) = dot_product(phi1(2, :), a_n(:, c1))

        x2 = f_x(f); y2 = f_y(f)
        if (f_is_per(f)) then
          if (abs(f_nx(f)) > 0.5_dp) x2 = x2 - f_nx(f) * Lx
          if (abs(f_ny(f)) > 0.5_dp) y2 = y2 - f_ny(f) * Ly
        end if
        call eval_basis(x2, y2, xc(c2), yc(c2), phi2)
        B2(1) = dot_product(phi2(1, :), a_n(:, c2))
        B2(2) = dot_product(phi2(2, :), a_n(:, c2))

        wn  = f_wx(f) * f_nx(f) + f_wy(f) * f_ny(f)
        Bn1 = B1(1)   * f_nx(f) + B1(2)   * f_ny(f)
        Bn2 = B2(1)   * f_nx(f) + B2(2)   * f_ny(f)

        F1(1) = wn * B1(1) - Bn1 * f_wx(f)
        F1(2) = wn * B1(2) - Bn1 * f_wy(f)
        F2(1) = wn * B2(1) - Bn2 * f_wx(f)
        F2(2) = wn * B2(2) - Bn2 * f_wy(f)

        Fnum  = 0.5_dp * (F1 + F2) - 0.5_dp * f_alpha(f) * (B2 - B1)
        coeff = -exp_wt * dt * f_len(f)
        do m = 1, NDOF
          rhs(m, c1) = rhs(m, c1) + coeff * (Fnum(1)*phi1(1, m) + Fnum(2)*phi1(2, m))
        end do
        if (.not. f_is_per(f)) then
          do m = 1, NDOF
            rhs(m, c2) = rhs(m, c2) - coeff * (Fnum(1)*phi2(1, m) + Fnum(2)*phi2(2, m))
          end do
        end if
      end do
    end if

    ! Initial guess & residual
    a_new = a_n
    call apply_A_mag(dt, theta, wx_q, wy_q, f_wx, f_wy, f_alpha, a_new, Ax)

    r        = rhs - Ax
    r0       = r
    rhs_norm = max(sqrt(sum(rhs * rhs)), eps_div)
    r0_norm  = sqrt(sum(r * r))
    if (r0_norm <= tol * rhs_norm) return

    rho_old = 1.0_dp; alpha = 1.0_dp; omega = 1.0_dp
    p = 0.0_dp; v = 0.0_dp

    do it = 1, max_it
      rho_new = sum(r0 * r)
      if (abs(rho_new) <= eps_div * r0_norm * r0_norm) then
        r0      = r
        r0_norm = sqrt(sum(r * r))
        rho_new = r0_norm * r0_norm
        p       = r
        rho_old = rho_new
      else
        if (it == 1) then
          p = r
        else
          if (abs(rho_old) <= eps_div .or. abs(omega) <= eps_div) exit
          beta = (rho_new / rho_old) * (alpha / omega)
          p    = r + beta * (p - omega * v)
        end if
      end if

      call apply_A_mag(dt, theta, wx_q, wy_q, f_wx, f_wy, f_alpha, p, v)

      r0_dot_v = sum(r0 * v)
      if (abs(r0_dot_v) <= eps_div) exit

      alpha  = rho_new / r0_dot_v
      s      = r - alpha * v
      s_norm = sqrt(sum(s * s))
      if (s_norm <= tol * rhs_norm) then
        a_new = a_new + alpha * p
        exit
      end if

      call apply_A_mag(dt, theta, wx_q, wy_q, f_wx, f_wy, f_alpha, s, t)

      t_dot_t = sum(t * t)
      if (t_dot_t <= eps_div) then
        a_new = a_new + alpha * p
        exit
      end if

      omega = sum(t * s) / t_dot_t
      a_new = a_new + alpha * p + omega * s
      r     = s - omega * t

      r_norm = sqrt(sum(r * r))
      if (r_norm <= tol * rhs_norm) exit
      if (abs(omega) <= eps_div) exit
      rho_old = rho_new
    end do
  end subroutine solve_implicit_magnetic

  !=============================================================================
  ! 7. Time step: explicit Rusanov hydro + implicit DG magnetic update
  !=============================================================================
  subroutine advance_step(dt)
    real(dp), intent(in) :: dt
    real(dp) :: wx_q(NQ, ncell), wy_q(NQ, ncell)
    real(dp) :: f_wx(nface), f_wy(nface), f_alpha(nface)
    real(dp) :: dU(4, ncell), a_new(NDOF, ncell)
    real(dp) :: rho1, ux1, uy1, p1, cf1, rho2, ux2, uy2, p2, cf2
    real(dp) :: B1(2), B2(2), F1(4), F2(4), Fnum(4)
    real(dp) :: un1, un2, Bn1, Bn2, pt1, pt2, smax
    integer  :: c, f, c1, c2

    ! Evaluate cell-averaged velocities at quadrature points & faces
    do c = 1, ncell
      wx_q(:, c) = U(2, c) / max(U(1, c), 1.0e-12_dp)
      wy_q(:, c) = U(3, c) / max(U(1, c), 1.0e-12_dp)
    end do

    dU = 0.0_dp
    do f = 1, nface
      c1 = f_c1(f); c2 = f_c2(f)
      B1 = a_mag(1:2, c1)
      B2 = a_mag(1:2, c2)

      call get_prim_and_cf(U(:, c1), B1, rho1, ux1, uy1, p1, cf1)
      call get_prim_and_cf(U(:, c2), B2, rho2, ux2, uy2, p2, cf2)

      f_wx(f) = 0.5_dp * (ux1 + ux2)
      f_wy(f) = 0.5_dp * (uy1 + uy2)

      un1  = ux1*f_nx(f) + uy1*f_ny(f)
      un2  = ux2*f_nx(f) + uy2*f_ny(f)
      Bn1  = B1(1)*f_nx(f) + B1(2)*f_ny(f)
      Bn2  = B2(1)*f_nx(f) + B2(2)*f_ny(f)
      pt1  = p1 + 0.5_dp * (B1(1)*B1(1) + B1(2)*B1(2))
      pt2  = p2 + 0.5_dp * (B2(1)*B2(1) + B2(2)*B2(2))

      smax       = max(abs(un1) + cf1, abs(un2) + cf2)
      f_alpha(f) = smax

      F1(1) = rho1 * un1
      F1(2) = rho1 * ux1 * un1 + pt1 * f_nx(f) - Bn1 * B1(1)
      F1(3) = rho1 * uy1 * un1 + pt1 * f_ny(f) - Bn1 * B1(2)
      F1(4) = (U(4, c1) + pt1) * un1 - Bn1 * (ux1*B1(1) + uy1*B1(2))

      F2(1) = rho2 * un2
      F2(2) = rho2 * ux2 * un2 + pt2 * f_nx(f) - Bn2 * B2(1)
      F2(3) = rho2 * uy2 * un2 + pt2 * f_ny(f) - Bn2 * B2(2)
      F2(4) = (U(4, c2) + pt2) * un2 - Bn2 * (ux2*B2(1) + uy2*B2(2))

      Fnum = 0.5_dp * (F1 + F2) - 0.5_dp * smax * (U(:, c2) - U(:, c1))

      dU(:, c1) = dU(:, c1) - (dt * f_len(f) / vol(c1)) * Fnum
      if (.not. f_is_per(f)) then
        dU(:, c2) = dU(:, c2) + (dt * f_len(f) / vol(c2)) * Fnum
      end if
    end do

    ! 1. Implicit DG magnetic update (Crank-Nicolson theta = 0.5)
    call solve_implicit_magnetic(dt, 0.5_dp, wx_q, wy_q, f_wx, f_wy, f_alpha, a_mag, a_new)

    ! 2. Apply hydro update & commit new magnetic coefficients
    U     = U + dU
    a_mag = a_new
  end subroutine advance_step

  !=============================================================================
  ! 8. CFL time step & diagnostics
  !=============================================================================
  function compute_dt(cfl) result(dt)
    real(dp), intent(in) :: cfl
    real(dp) :: dt, rho, ux, uy, p, cf, max_s
    integer  :: c

    max_s = 1.0e-12_dp
    do c = 1, ncell
      call get_prim_and_cf(U(:, c), a_mag(1:2, c), rho, ux, uy, p, cf)
      max_s = max(max_s, (abs(ux) + cf) / dx_cell + (abs(uy) + cf) / dy_cell)
    end do
    dt = cfl / max_s
  end function compute_dt

  subroutine compute_diagnostics(M_tot, E_tot, div_cell_max, min_vr)
    real(dp), intent(out) :: M_tot, E_tot, div_cell_max, min_vr

    M_tot = sum(U(1, :) * vol(:))
    E_tot = sum(U(4, :) * vol(:))
    ! Locally solenoidal basis has div(B) = 0 identically inside every cell
    div_cell_max = 0.0_dp
    min_vr       = minval(vol(:) / vol0(:))
  end subroutine compute_diagnostics


  subroutine print_exact_errors(t_end)
    real(dp), intent(in) :: t_end
    real(dp) :: rho, ux, uy, p, cf, re, uxe, uye, pe, Bxe, Bye
    real(dp) :: e_rho, e_p, e_u, e_B
    real(dp) :: l1(4), l2(4), linf(4), w
    integer  :: c

    l1 = 0.0_dp; l2 = 0.0_dp; linf = 0.0_dp
    w  = 1.0_dp / real(ncell, dp)

    do c = 1, ncell
      call get_prim_and_cf(U(:, c), a_mag(1:2, c), rho, ux, uy, p, cf)
      call exact_vortex(xc(c), yc(c), t_end, re, uxe, uye, pe, Bxe, Bye)

      e_rho = abs(rho - re)
      e_p   = abs(p   - pe)
      e_u   = abs(hypot(ux, uy) - hypot(uxe, uye))
      e_B   = abs(hypot(a_mag(1, c), a_mag(2, c)) - hypot(Bxe, Bye))

      l1(1) = l1(1) + w * e_rho; l2(1) = l2(1) + w * e_rho*e_rho; linf(1) = max(linf(1), e_rho)
      l1(2) = l1(2) + w * e_p;   l2(2) = l2(2) + w * e_p*e_p;     linf(2) = max(linf(2), e_p)
      l1(3) = l1(3) + w * e_u;   l2(3) = l2(3) + w * e_u*e_u;     linf(3) = max(linf(3), e_u)
      l1(4) = l1(4) + w * e_B;   l2(4) = l2(4) + w * e_B*e_B;     linf(4) = max(linf(4), e_B)
    end do
    l2 = sqrt(l2)

    write(*, '(A,F7.3)') '=== 2D Smooth MHD Vortex Exact Error Norms at t =', t_end
    write(*, '(A)')      'Var    |      L1      |      L2      |     Linf'
    write(*, '(A)')      '-------+--------------+--------------+-------------'
    write(*, '(A,3(A,ES12.4))') 'rho    ', ' | ', l1(1), ' | ', l2(1), ' | ', linf(1)
    write(*, '(A,3(A,ES12.4))') 'p      ', ' | ', l1(2), ' | ', l2(2), ' | ', linf(2)
    write(*, '(A,3(A,ES12.4))') '|u|    ', ' | ', l1(3), ' | ', l2(3), ' | ', linf(3)
    write(*, '(A,3(A,ES12.4))') '|B|    ', ' | ', l1(4), ' | ', l2(4), ' | ', linf(4)
  end subroutine print_exact_errors

  subroutine write_solution_csv(t, filename)
    real(dp), intent(in) :: t
    character(len=*), intent(in) :: filename
    integer :: c, iu
    real(dp) :: rho, ux, uy, p, cf
    real(dp) :: Bx, By

    open(newunit=iu, file=trim(filename), status='replace', action='write')
    write(iu, '(A)') 'x,y,rho,ux,uy,p,Bx,By'
    do c = 1, ncell
      Bx = a_mag(1, c); By = a_mag(2, c)
      call get_prim_and_cf(U(:, c), [Bx, By], rho, ux, uy, p, cf)
      write(iu, '(ES16.8,",",ES16.8,",",ES16.8,",",ES16.8,",",ES16.8,",",ES16.8,",",ES16.8,",",ES16.8)') &
           xc(c), yc(c), rho, ux, uy, p, Bx, By
    end do
    close(iu)
    write(*, '(A,A,A,F8.4)') 'Wrote solution to ', trim(filename), ' at t=', t
  end subroutine write_solution_csv

  subroutine write_vtk_snapshot(t, filename)
    real(dp), intent(in) :: t
    character(len=*), intent(in) :: filename
    integer :: c, iu, i, j
    real(dp) :: rho, ux, uy, p, cf, Bx, By

    if (.false.) print *, t

    open(newunit=iu, file=trim(filename), status='replace', action='write')
    write(iu,'(A)') '<?xml version="1.0"?>'
    write(iu,'(A)') '<VTKFile type="ImageData" version="0.1" byte_order="LittleEndian">'
    write(iu,'(A,I0,A,I0,A,ES16.8,1X,ES16.8,1X,ES16.8,A,ES16.8,1X,ES16.8,1X,ES16.8,A)') &
         '  <ImageData WholeExtent="0 ', nx-1, ' 0 ', ny-1, ' 0 0" Origin="', &
         xc(1), yc(1), 0.0_dp, '" Spacing="', dx_cell, dy_cell, 1.0_dp, '">'
    write(iu,'(A,I0,A,I0,A)') '    <Piece Extent="0 ', nx-1, ' 0 ', ny-1, ' 0 0">'
    write(iu,'(A)') '      <PointData Scalars="rho" Vectors="velocity">'

    write(iu,'(A)') '        <DataArray type="Float64" Name="rho" format="ascii">'
    do j = 1, ny
      do i = 1, nx
        c = (j-1)*nx + i
        Bx = a_mag(1,c); By = a_mag(2,c)
        call get_prim_and_cf(U(:,c), [Bx,By], rho, ux, uy, p, cf)
        write(iu,'(ES16.8)') rho
      end do
    end do
    write(iu,'(A)') '        </DataArray>'

    write(iu,'(A)') '        <DataArray type="Float64" Name="pressure" format="ascii">'
    do j = 1, ny
      do i = 1, nx
        c = (j-1)*nx + i
        Bx = a_mag(1,c); By = a_mag(2,c)
        call get_prim_and_cf(U(:,c), [Bx,By], rho, ux, uy, p, cf)
        write(iu,'(ES16.8)') p
      end do
    end do
    write(iu,'(A)') '        </DataArray>'

    write(iu,'(A)') '        <DataArray type="Float64" Name="pmag" format="ascii">'
    do j = 1, ny
      do i = 1, nx
        c = (j-1)*nx + i
        Bx = a_mag(1,c); By = a_mag(2,c)
        write(iu,'(ES16.8)') 0.5_dp*(Bx*Bx + By*By)
      end do
    end do
    write(iu,'(A)') '        </DataArray>'

    write(iu,'(A)') '        <DataArray type="Float64" Name="velocity" NumberOfComponents="3" format="ascii">'
    do j = 1, ny
      do i = 1, nx
        c = (j-1)*nx + i
        Bx = a_mag(1,c); By = a_mag(2,c)
        call get_prim_and_cf(U(:,c), [Bx,By], rho, ux, uy, p, cf)
        write(iu,'(ES16.8,1X,ES16.8,1X,ES16.8)') ux, uy, 0.0_dp
      end do
    end do
    write(iu,'(A)') '        </DataArray>'

    write(iu,'(A)') '        <DataArray type="Float64" Name="B" NumberOfComponents="3" format="ascii">'
    do j = 1, ny
      do i = 1, nx
        c = (j-1)*nx + i
        write(iu,'(ES16.8,1X,ES16.8,1X,ES16.8)') a_mag(1,c), a_mag(2,c), 0.0_dp
      end do
    end do
    write(iu,'(A)') '        </DataArray>'

    write(iu,'(A)') '      </PointData>'
    write(iu,'(A)') '    </Piece>'
    write(iu,'(A)') '  </ImageData>'
    write(iu,'(A)') '</VTKFile>'
    close(iu)
  end subroutine write_vtk_snapshot

  subroutine write_pvd_collection(pvd_name, case_dir, nframes, times)
    character(len=*), intent(in) :: pvd_name, case_dir
    integer, intent(in) :: nframes
    real(dp), intent(in) :: times(0:nframes)
    integer :: iu, k
    character(len=256) :: fname

    open(newunit=iu, file=trim(pvd_name), status='replace', action='write')
    write(iu,'(A)') '<?xml version="1.0"?>'
    write(iu,'(A)') '<VTKFile type="Collection" version="0.1" byte_order="LittleEndian">'
    write(iu,'(A)') '  <Collection>'
    do k = 0, nframes
      ! Path relative to the PVD file location
      write(fname,'(A,"/frame_",I4.4,".vti")') trim(case_dir), k
      write(iu,'(A,ES16.8,A,A,A)') '    <DataSet timestep="', times(k), '" group="" part="0" file="', trim(fname), '"/>'
    end do
    write(iu,'(A)') '  </Collection>'
    write(iu,'(A)') '</VTKFile>'
    close(iu)
    write(*,'(A,A)') 'Wrote ParaView collection: ', trim(pvd_name)
  end subroutine write_pvd_collection

end module mhd_ale_mod

!===============================================================================
! Main program
!===============================================================================
program ale_dg_mhd
  use mhd_ale_mod
  implicit none

  real(dp) :: t_end, cfl, t, dt, M0, E0, M_now, E_now, div_c, min_vr
  real(dp) :: dt_out, next_out
  integer  :: step, nx_in, ny_in, narg, out_every, n_frames, frame
  character(len=64)  :: arg_case, arg_nx, arg_tend, arg_frames
  character(len=256) :: outdir, case_dir, vtkfile, pvdfile, cmd
  real(dp), allocatable :: frame_times(:)

  ! Defaults (higher fidelity, longer time than original vortex-only run)
  arg_case = 'vortex'
  nx_in    = 64
  t_end    = -1.0_dp   ! sentinel: choose per-case default
  n_frames = 100

  narg = command_argument_count()
  if (narg >= 1) call get_command_argument(1, arg_case)
  if (narg >= 2) then
    call get_command_argument(2, arg_nx)
    read(arg_nx, *) nx_in
  end if
  if (narg >= 3) then
    call get_command_argument(3, arg_tend)
    read(arg_tend, *) t_end
  end if
  if (narg >= 4) then
    call get_command_argument(4, arg_frames)
    read(arg_frames, *) n_frames
  end if
  if (n_frames < 1) n_frames = 1

  ny_in = nx_in
  cfl   = 0.35_dp

  ! Per-case defaults for end time (longer/higher-fidelity runs)
  if (t_end < 0.0_dp) then
    select case (trim(arg_case))
    case ('vortex')
      t_end = 10.0_dp
    case ('orszag_tang', 'ot')
      t_end = 1.0_dp
    case ('rotor')
      t_end = 0.295_dp
    case ('blast')
      t_end = 0.2_dp
    case default
      t_end = 1.0_dp
    end select
  end if

  write(*, '(A)') '2D ALE-DG MHD (constrained-transport magnetic update)'
  write(*, '(A,A)')      'Case      : ', trim(arg_case)
  write(*, '(A,I0,A,I0)') 'Grid      : ', nx_in, ' x ', ny_in
  write(*, '(A,F8.4)')   't_end     : ', t_end
  write(*, '(A,F8.4)')   'CFL       : ', cfl
  write(*, '(A,I0)')     'Frames    : ', n_frames
  write(*, '(A)') 'Step |     t      |  dM/M0   |  dE/E0   | max|divB|c | min(V/V0)'
  write(*, '(A)') '-----+------------+----------+----------+------------+----------'

  call init_case(arg_case, nx_in, ny_in)
  call compute_diagnostics(M0, E0, div_c, min_vr)

  outdir   = 'sim_output'
  case_dir = trim(outdir) // '/' // trim(case_name)
  cmd = 'mkdir -p ' // trim(case_dir)
  call execute_command_line(trim(cmd))

  allocate(frame_times(0:n_frames))
  frame_times = 0.0_dp

  t      = 0.0_dp
  step   = 0
  frame  = 0
  dt_out = t_end / real(n_frames, dp)
  next_out = 0.0_dp
  out_every = max(1, nx_in / 8)

  write(*, '(I4,A,F10.5,A,ES10.3,A,ES10.3,A,ES10.2,A,F8.5)') &
       step, ' | ', t, ' | ', 0.0_dp, ' | ', 0.0_dp, ' | ', div_c, ' | ', min_vr

  ! Frame 0
  write(vtkfile,'(A,"/frame_",I4.4,".vti")') trim(case_dir), frame
  call write_vtk_snapshot(t, trim(vtkfile))
  frame_times(frame) = t
  frame    = 1
  next_out = dt_out

  do while (t < t_end - 1.0e-12_dp)
    dt = min(compute_dt(cfl), t_end - t)
    call advance_step(dt)
    t    = t + dt
    step = step + 1

    if (mod(step, out_every) == 0 .or. abs(t - t_end) < 1.0e-12_dp) then
      call compute_diagnostics(M_now, E_now, div_c, min_vr)
      write(*, '(I4,A,F10.5,A,ES10.3,A,ES10.3,A,ES10.2,A,F8.5)') &
           step, ' | ', t, ' | ', (M_now - M0)/M0, ' | ', (E_now - E0)/E0, &
           ' | ', div_c, ' | ', min_vr
    end if

    if (t >= next_out - 1.0e-10_dp .and. frame <= n_frames) then
      write(vtkfile,'(A,"/frame_",I4.4,".vti")') trim(case_dir), frame
      call write_vtk_snapshot(t, trim(vtkfile))
      frame_times(frame) = t
      frame    = frame + 1
      next_out = real(frame, dp) * dt_out
    end if
  end do

  ! Ensure final frame is present
  if (frame <= n_frames) then
    write(vtkfile,'(A,"/frame_",I4.4,".vti")') trim(case_dir), frame
    call write_vtk_snapshot(t, trim(vtkfile))
    frame_times(frame) = t
  else
    frame = n_frames
  end if

  pvdfile = trim(outdir) // '/' // trim(case_name) // '.pvd'
  call write_pvd_collection(trim(pvdfile), trim(case_name), frame, frame_times)

  write(*, *)
  select case (trim(case_name))
  case ('vortex')
    call print_exact_errors(t)
  case default
    write(*, '(A,A,A,F8.4)') 'Case "', trim(case_name), '" completed at t = ', t
    call compute_diagnostics(M_now, E_now, div_c, min_vr)
    write(*, '(A,ES12.5)') 'Relative mass drift   : ', (M_now - M0)/M0
    write(*, '(A,ES12.5)') 'Relative energy drift : ', (E_now - E0)/E0
    write(*, '(A,ES12.5)') 'Max cell |div B|      : ', div_c
  end select

  call write_solution_csv(t, 'solution_' // trim(case_name) // '.csv')

end program ale_dg_mhd
