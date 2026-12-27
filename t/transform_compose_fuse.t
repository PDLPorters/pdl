use strict;
use warnings;
use PDL::LiteF;
use PDL::Transform;
use Test::More;
use Test::PDL;
use Test::Exception;

subtest 'stack-based try_fuse and Linear::try_fuse hardening' => sub {
  my $t1 = t_linear(scale => [2, 3], pre => [1, -1], post => [0.5, 2]);
  my $t2 = t_linear(rot => 30, pre => [-2, 1], post => [3, -4]);
  my $t3 = t_linear(scale => [0.5, 4], post => [1, 1]);

  my $fused = $t3 x $t2 x $t1;
  isa_ok($fused, 'PDL::Transform::Linear', '3-way linear composition collapses to single Linear');

  my $pts = pdl([1, 2], [-3, 4], [0.5, -1.5]);
  my $expected = $t3->apply($t2->apply($t1->apply($pts)));
  is_pdl($fused->apply($pts), $expected, '3-way fused apply matches sequential apply');
  is_pdl($fused->invert($expected), $pts, '3-way fused invert recovers input');

  # Dimension-polymorphic idim == 0 / odim == 0
  my $poly = t_linear(scale => [2, 2]);
  $poly->{idim} = 0;
  $poly->{odim} = 0;
  $poly->{params}{idim} = 0;
  $poly->{params}{odim} = 0;
  my $t_fixed = t_linear(scale => [3, 4]);
  my $poly_fused = $t_fixed x $poly;
  isa_ok($poly_fused, 'PDL::Transform::Linear', 'dimension-polymorphic Linear fuses');
  is($poly_fused->{idim}, 2, 'polymorphic fused idim resolved');
  is($poly_fused->{odim}, 2, 'polymorphic fused odim resolved');

  # Incompatible metadata prevents fusion
  my $u1 = t_linear(scale => [2, 2], ounit => ['m', 'm']);
  my $u2 = t_linear(scale => [3, 3], iunit => ['deg', 'deg']);
  my $unfused_unit = $u2 x $u1;
  isa_ok($unfused_unit, 'PDL::Transform::Composition', 'incompatible iunit/ounit prevents fusion');

  my $ty1 = t_linear(scale => [2, 2], otype => ['X', 'Y']);
  my $ty2 = t_linear(scale => [3, 3], itype => ['RA', 'DEC']);
  my $unfused_type = $ty2 x $ty1;
  isa_ok($unfused_type, 'PDL::Transform::Composition', 'incompatible itype/otype prevents fusion');

  # Compatible metadata fuses
  my $c1 = t_linear(scale => [2, 2], ounit => ['m', 'm'], otype => ['X', 'Y']);
  my $c2 = t_linear(scale => [3, 3], iunit => ['m', 'm'], itype => ['X', 'Y']);
  my $fused_meta = $c2 x $c1;
  isa_ok($fused_meta, 'PDL::Transform::Linear', 'compatible metadata fuses');

  # Singular / non-invertible factor forces inv => undef
  my $sing = t_linear(matrix => pdl([1, 0], [0, 0]));
  my $reg  = t_linear(scale => [2, 3]);
  my $fused_sing = $reg x $sing;
  isa_ok($fused_sing, 'PDL::Transform::Linear', 'singular linear still fuses');
  ok(!defined($fused_sing->{inv}), 'fused singular linear has inv => undef');
  throws_ok { $fused_sing->invert(pdl(1, 2)) } qr/no inverse/i, 'inverting singular fused linear croaks';
};

done_testing();
