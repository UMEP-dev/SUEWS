:doc-source: hand-written

Timestep coupling, solver mechanics and scheme status
=====================================================

.. _aerodynamic_resistance_limit:

Aerodynamic resistance and stability
------------------------------------

SUEWS (Surface Urban Energy and Water Balance Scheme) bounds stability in ``cal_Stab`` by clipping :math:`(z-d)/L` to :math:`[-2, 0.5]`.
The core aerodynamic-resistance calculation has no upper limit on :math:`r_a`; its former cap of 120 s |m^-1| has been removed.
The 0.001 m |s^-1| friction-velocity floor in ``cal_Stab`` is replaced by a numerical division guard of 1e-12 m |s^-1|.
The lower limit of 10 s |m^-1| on core :math:`r_a` is unchanged.
These changes do not remove the diagnostic MOST/RSL friction-velocity floors of 0.001 and 0.15 m |s^-1| or the RSL :math:`L_c/L` clip.

The inner stability calculation solves for :math:`(z-d)/L` consistent with the current sensible heat flux.
The flux sign selects the stable or unstable branch, and residual samples are taken outwards from neutral.
A positive sampled local minimum triggers golden-section minimisation over its neighbouring cells, including a descending final cell at the clip, so a pair of roots between positive scan points can be detected.
The first root is bracketed between the inner sample and the minimum, or between samples with opposite signs, and refined by Illinois false position until the residual magnitude or bracket width is at most :math:`10^{-12}`.
The root nearest neutral is selected; if there is no root before the branch limit, the calculation returns the stable clip of 0.5 or the unstable clip of -2.
Zero sensible heat flux gives neutral stability.
Friction velocity, temperature scale and Obukhov length are recomputed from the accepted stability parameter, including after relaxation.
For :math:`| (z-d)/L | \leq 10^{-12}`, Obukhov length is the largest finite double-precision value with the sign of the stability parameter: downstream height-to-length ratios remain finite and effectively zero.
This avoids a zero or stale Obukhov length at neutral cancellation.

The clip bounds the product :math:`r_a U`, not :math:`r_a`, so resistance can exceed 120 s |m^-1| at light wind.
Without the cap, the outer surface-temperature iteration can alternate between unstable conditions with a low :math:`r_a` and the stable clip with a high :math:`r_a`, while residual sensible heat flux changes sign.
To damp this, :math:`(z-d)/L` is under-relaxed between passes of the iteration,

.. math::

   \zeta_n = \zeta_{n-1} + \alpha_n\,(\zeta^{*}_n - \zeta_{n-1}),

where :math:`\zeta^{*}_n` is solved from the current sensible heat flux and :math:`\zeta_{n-1}` was used in the previous pass.
The first pass takes the solved value unchanged; passes 2 to 10 use :math:`\alpha_n=0.3`.
After ten passes the factor decays by 0.7 per pass, whether or not a stable fold has been diagnosed.
The decay leaves earlier passes unchanged relative to fixed-factor relaxation.
Near the stable fold the solved value can jump from a small :math:`(z-d)/L` to the stable clip as downward sensible heat flux grows.
The outer iteration stops when the surface temperature changes by no more than 0.05 K between passes and, over the same pass, :math:`(z-d)/L` has changed by less than 0.005 and the free-convection velocity (below) by less than 0.005 m |s^-1|.
The temperature test alone can pass while the relaxed stability is still moving, which leaves :math:`r_a` alternating from one timestep to the next.
The decaying factor can still end the iteration on these tests without reaching a fixed point (decay-assisted termination).
Passing these tests does not establish a vanishing unrelaxed stability residual or bound differences from the unrelaxed model.
After the loop, any required flux-sign reconciliation uses the unrelaxed solve and recomputes its dependent scales.

With resistance method 2, the stability-corrected resistance before any velocity scale is added is

.. math::

   r_{a,0} = \frac{\left[\ln\left(\frac{z-d}{z_{0m}}\right) - \psi_m\right]\left[\ln\left(\frac{z-d}{z_{0v}}\right) - \psi_h\right]}{k^2 U},

where :math:`\psi_m` and :math:`\psi_h` are the stability functions for momentum and heat at :math:`(z-d)/L` less their values at :math:`z_{0m}/L` and :math:`z_{0v}/L`.
The neutral equation, used when :math:`(z-d)/L` is zero or :math:`u_* = 0`, takes :math:`\psi_m = \psi_h = 0`.

On the unstable branch, :math:`r_a` includes a free-convection velocity scale.
At light wind, the mean wind :math:`U` understates the exchange that convective eddies maintain, so stability alone would let :math:`r_a` grow as :math:`1/U`.
The velocity scale is

.. math::

   w_f = \left(\frac{g}{T_a}\,H\,(z-d)\right)^{1/3}, \qquad H = \frac{Q_H}{\rho c_p},

with :math:`Q_H` the sensible heat flux of the current pass and :math:`w_f = 0` when :math:`Q_H \leq 0`.
The resistance uses the effective wind :math:`U_e = \sqrt{U^2 + \max(w_{min}, w_f)^2}` in place of :math:`U`, where :math:`w_{min}` is the minimum velocity scale described below, so :math:`r_a` is :math:`r_{a,0}` multiplied by :math:`U/U_e`.
The interfacial part, :math:`\ln(z_{0m}/z_{0v})/(k u_*)`, scales the same way, through :math:`u_* U_e/U`; no further convective velocity is added to :math:`u_*`.
The roughness length for heat, :math:`z_{0v}`, keeps the original :math:`u_*`, and the friction velocity used elsewhere in the model is unchanged.
While :math:`w_f \leq w_{min}` the unstable resistance is :math:`r_{a,0}` multiplied by :math:`U/\sqrt{U^2 + w_{min}^2}`, and :math:`w_f` does not change it.
Because :math:`w_f` responds to :math:`Q_H^{1/3}`, feeding it straight back can make the outer iteration alternate; the unbounded slope as :math:`Q_H` approaches zero from above no longer reaches :math:`r_a`, since a :math:`w_f` below :math:`w_{min}` leaves it unchanged, but the slope break at :math:`w_f = w_{min}` and the response above it remain.
:math:`w_f` is therefore under-relaxed between passes with the same factor :math:`\alpha_n` as :math:`(z-d)/L`; the first pass and the post-loop reconciliation take the value from the current heat flux.
The EHC storage heat method recomputes the resistance from the residual sensible heat flux within a pass; that call relaxes both :math:`(z-d)/L` and :math:`w_f` against the values accepted before the pass, so each pass applies one damping step, from the latest heat flux.
Once :math:`w_f` exceeds :math:`w_{min}`, the free-convection term lowers :math:`r_a` further, most at light wind, which raises evaporation from wet and open-water surfaces.

On every stability branch of the resistance, stable, neutral and unstable, :math:`r_a` also includes a minimum velocity scale :math:`w_{min} = 0.1` m |s^-1|; the legacy resistance methods without stability functions (Monteith 1965 and Thom and Oliver 1977) are unchanged.
At light wind the mean wind understates the exchange that unresolved motions, such as meandering and submeso motions, keep up, and without it :math:`r_a` grows as :math:`1/U`, on the stable side until the stability clip is reached.
The resistance uses the effective wind :math:`U_e = \sqrt{U^2 + w_{min}^2}` in place of :math:`U` on stable steps and in the neutral equation, and :math:`U_e = \sqrt{U^2 + \max(w_{min}, w_f)^2}` on unstable steps, so :math:`r_a` is :math:`r_{a,0}` multiplied by :math:`U/U_e`; no velocity scale is added to :math:`u_*`, and the friction-velocity calculation is unchanged.
The quadrature form follows the generalised velocity scale of :cite:t:`MS95` (their Eqs. 20 and 22), :math:`\langle V \rangle^2 = |\langle \mathbf{V} \rangle|^2 + w_{fc}^2 + V_{sg}^2`, in which the subgrid velocity scale :math:`V_{sg}` is added at every stability and the convective velocity is zero when the heat flux is downward.
On unstable steps SUEWS departs from their form: it adds the larger of :math:`w_{min}` and :math:`w_f`, not both, so wherever :math:`w_f \geq w_{min}` the resistance is that of the free-convection term alone, and only the light-wind steps with weaker convection take :math:`w_{min}`.
:math:`r_a` has a slope break, not a jump, where :math:`w_f` crosses :math:`w_{min}`.
SUEWS does not adopt the globally constant :math:`V_{sg} = 0.5` m |s^-1| suggested by :cite:t:`MS95` (p. 3040): their :math:`V_{sg}` is a spatial, grid-scale velocity from aircraft averages over 5 to 30 km that grows with grid size and is too large for hundred-metre urban grids.
Instead, :math:`w_{min} = 0.1` m |s^-1| is chosen as an empirical lower bound aligned with the practical measurement threshold of sonic anemometers under very stable conditions and with minimum wind speeds in the Urban-PLUMBER observations.
This choice carries uncertainty: the exact threshold depends on instrumentation, quality control and whether the forcing wind is already scalar-averaged (which may retain part of the meandering motion), and remains subject to multi-site evaluation.
Because the same :math:`w_{min}` acts on both sides of neutral and does not depend on :math:`(z-d)/L`, :math:`r_a` is continuous where :math:`(z-d)/L` changes sign whenever :math:`w_f \leq w_{min}`, and at fixed wind and roughness :math:`w_{min}` introduces no additional dip on the stable side: stable :math:`r_a` follows the stability functions, which themselves fall by a few parts in :math:`10^4` where their switch at :math:`|(z-d)/L| = 10^{-4}` acts on the roughness-height terms; a :math:`w_{min}` applied on the stable side only would either change :math:`r_a` at neutral by :math:`U_e/U`, about ten-fold at the 0.01 m |s^-1| wind floor, or, if faded in from neutral, make :math:`r_a` fall as stability grows at light wind.
A :math:`w_f` above :math:`w_{min}` retained by the between-pass relaxation can still make :math:`r_a` differ across the sign change, as a non-zero :math:`w_f` did before :math:`w_{min}` was added.
The neutral equation is used when the stability parameter :math:`(z-d)/L` is zero or :math:`u_* = 0`; :math:`L` itself must be non-zero, because the stability functions divide by it.
At the stable clip the resistance at light wind tends to a finite value, :math:`r_{a,0}` times :math:`U/w_{min}`, rather than growing as :math:`1/U`.

Convective boundary layer
-------------------------

A convective boundary layer (CBL) slab model :cite:`CG01` calculates the CBL height, temperature and humidity during daytime :cite:`O15`.
