use strict;
use warnings;

use Test::More;
use PDL::PP qw(Foo::Bar Foo::Bar foobar);

pp_bless('Foo::Bar');

subtest basic => sub {
  # $::PP_VERBOSE = 1;
  my $obj = pp_def(foo =>
    Pars => 'a(n)',
    GenericTypes => ['D'],
    Code => PDL::PP::pp_line_numbers(__LINE__, <<'EOF'),
something($P(a));
EOF
  );
  # warn line_no($obj->{ReadDataCodeParsed});
  is line_no($obj->{ReadDataCodeParsed}), <<'EOF';

PDL_LINENO_START PDLCode.pm
if (!$PRIV(broadcast).incs) $CROAK("broadcast.incs NULL");
/* broadcastloop declarations */
int __brcloopval;
register PDL_Indx __tind0,__tind1; /* counters along dim */
register PDL_Indx __tnpdls = $PRIV(broadcast).npdls;
/* dims here are how many steps along those dims */
PDL_LINENO_END

PDL_LINENO_START PDLCode.pm
register PDL_Indx __tinc0_a = PDL_BRC_INC($PRIV(broadcast).incs,__tnpdls,0,0);
register PDL_Indx __tinc1_a = PDL_BRC_INC($PRIV(broadcast).incs,__tnpdls,0,1);
PDL_LINENO_END
#define PDL_BROADCASTLOOP_START_foo_readdata PDL_BROADCASTLOOP_START( \
  readdata, \
  $PRIV(broadcast), \
  $PRIV(vtable), \
  a_datap += __offsp[0]; \
  , \
  (  ,a_datap += __tinc1_a - __tinc0_a * __tdims0 \
  ), \
  (  ,a_datap += __tinc0_a \
  ) \
)
#define PDL_BROADCASTLOOP_END_foo_readdata PDL_BROADCASTLOOP_END( \
  $PRIV(broadcast), \
  a_datap -= __tinc1_a * __tdims1 + __offsp[0]; \
)

PDL_LINENO_START PdlParObj.pm
register PDL_Indx __inc_a_n = __privtrans->inc_sizes[PDL_INC_ID(__privtrans->vtable,0,0)]; (void)__inc_a_n;
PDL_LINENO_END


PDL_LINENO_START PDLCode.pm
#ifndef PDL_DECLARE_PARAMS_foo_1
#define PDL_DECLARE_PARAMS_foo_1(PDL_TYPE_OP,PDL_PPSYM_OP) \
  PDL_DECLARE_PARAMETER(PDL_TYPE_OP, a, ($PRIV(pdls)[0]), 1, PDL_PPSYM_OP)
#endif
PDL_LINENO_END

PDL_LINENO_START PDLCode.pm
#define PDL_IF_BAD(t,f) f

PDL_LINENO_START PDLCode.pm
switch ($PRIV(__datatype)) { /* Start generic switch */
PDL_LINENO_END

  PDL_LINENO_START PDLCode.pm
  case PDL_D: {
  PDL_LINENO_END

    PDL_LINENO_START PDLCode.pm
    PDL_DECLARE_PARAMS_foo_1(PDL_Double,D)
    PDL_LINENO_END

    PDL_LINENO_START PDLCode.pm
    PDL_BROADCASTLOOP_START_foo_readdata
    PDL_LINENO_END

        PDL_LINENO_START pp-code.t
        something(a_datap);
        PDL_LINENO_END
    PDL_LINENO_START PDLCode.pm
    PDL_BROADCASTLOOP_END_foo_readdata
    PDL_LINENO_END


  PDL_LINENO_START PDLCode.pm
  } break;
  PDL_LINENO_END

PDL_LINENO_START PDLCode.pm
  default: return PDL->make_error(PDL_EUSERERROR, "PP INTERNAL ERROR in foo: unhandled datatype(%d), only handles (D)! PLEASE MAKE A BUG REPORT", $PRIV(__datatype));
}
PDL_LINENO_END
#undef PDL_IF_BAD
PDL_LINENO_END
EOF
};

subtest decl_broadcastloop => sub {
  # $::PP_VERBOSE = 1;
  my $obj = pp_def(foo =>
    Pars => 'a(n)',
    GenericTypes => ['D'],
    Code => PDL::PP::pp_line_numbers(__LINE__, <<'EOF'),
int var = 0;
broadcastloop %{
  something($P(a));
%}
EOF
  );
  is line_no($obj->{ReadDataCodeParsed}), <<'EOF';

PDL_LINENO_START PDLCode.pm
if (!$PRIV(broadcast).incs) $CROAK("broadcast.incs NULL");
/* broadcastloop declarations */
int __brcloopval;
register PDL_Indx __tind0,__tind1; /* counters along dim */
register PDL_Indx __tnpdls = $PRIV(broadcast).npdls;
/* dims here are how many steps along those dims */
PDL_LINENO_END

PDL_LINENO_START PDLCode.pm
register PDL_Indx __tinc0_a = PDL_BRC_INC($PRIV(broadcast).incs,__tnpdls,0,0);
register PDL_Indx __tinc1_a = PDL_BRC_INC($PRIV(broadcast).incs,__tnpdls,0,1);
PDL_LINENO_END
#define PDL_BROADCASTLOOP_START_foo_readdata PDL_BROADCASTLOOP_START( \
  readdata, \
  $PRIV(broadcast), \
  $PRIV(vtable), \
  a_datap += __offsp[0]; \
  , \
  (  ,a_datap += __tinc1_a - __tinc0_a * __tdims0 \
  ), \
  (  ,a_datap += __tinc0_a \
  ) \
)
#define PDL_BROADCASTLOOP_END_foo_readdata PDL_BROADCASTLOOP_END( \
  $PRIV(broadcast), \
  a_datap -= __tinc1_a * __tdims1 + __offsp[0]; \
)

PDL_LINENO_START PdlParObj.pm
register PDL_Indx __inc_a_n = __privtrans->inc_sizes[PDL_INC_ID(__privtrans->vtable,0,0)]; (void)__inc_a_n;
PDL_LINENO_END


PDL_LINENO_START PDLCode.pm
#ifndef PDL_DECLARE_PARAMS_foo_1
#define PDL_DECLARE_PARAMS_foo_1(PDL_TYPE_OP,PDL_PPSYM_OP) \
  PDL_DECLARE_PARAMETER(PDL_TYPE_OP, a, ($PRIV(pdls)[0]), 1, PDL_PPSYM_OP)
#endif
PDL_LINENO_END

PDL_LINENO_START PDLCode.pm
#define PDL_IF_BAD(t,f) f

PDL_LINENO_START PDLCode.pm
switch ($PRIV(__datatype)) { /* Start generic switch */
PDL_LINENO_END

  PDL_LINENO_START PDLCode.pm
  case PDL_D: {
  PDL_LINENO_END

    PDL_LINENO_START PDLCode.pm
    PDL_DECLARE_PARAMS_foo_1(PDL_Double,D)
    PDL_LINENO_END

      PDL_LINENO_START pp-code.t
      int var = 0;

      PDL_LINENO_START PDLCode.pm
      PDL_BROADCASTLOOP_START_foo_readdata
      PDL_LINENO_END

        PDL_LINENO_END
        PDL_LINENO_START pp-code.t
          something(a_datap);

      PDL_LINENO_START PDLCode.pm
      PDL_BROADCASTLOOP_END_foo_readdata
      PDL_LINENO_END

      PDL_LINENO_END
      PDL_LINENO_START pp-code.t
      PDL_LINENO_END

  PDL_LINENO_START PDLCode.pm
  } break;
  PDL_LINENO_END

PDL_LINENO_START PDLCode.pm
  default: return PDL->make_error(PDL_EUSERERROR, "PP INTERNAL ERROR in foo: unhandled datatype(%d), only handles (D)! PLEASE MAKE A BUG REPORT", $PRIV(__datatype));
}
PDL_LINENO_END
#undef PDL_IF_BAD
PDL_LINENO_END
EOF
};

done_testing;

sub line_no {
  my ($text) = @_;
  $text =~ s#(PDL_LINENO_START) \d+ "(.+)"#
    my $label = $1;
    my ($base) = $2 =~ m{.*[/\\](.*)};
    "$label $base";
  #gme;
  $text;
}
