use strict;
use warnings;
use Test::More;
use PDL::Doc;
use PDL::Doc::Perldl;
use File::Spec::Functions qw(catfile updir);

my $mod_text = <<'EOF';
=head1 NAME

PDL::Example - does stuff

=head1 FALSE POSITIVES

=head2 not_function

=for ref

Not a doctor.

=head1 FUNCTIONS

EOF
my $cvf_text = <<'EOF';
=head2 convert_flowing

=for ref

Generic datatype data-flowing conversion function

=for usage

 $y = convert_flowing($x, $newtype);
 $y = $x->convert_flowing($newtype);

C<$newtype> is a type number.

=for example

 $y = convert_flowing($x, $newtype);

=for options

 CONVERTER  => 'ppmtogif',   # explicitly specify pbm converter
 FLAGS      => '-interlaced -transparent 0',  # flags for converter

=for sig

 Signature: (a(n), [o]b(), [t]tmp(n))

=for bad

Handles bad data.
EOF
my $pod_text = $mod_text . $cvf_text;
my $got = PDL::Doc::scantext($pod_text, 'Example.pod');
my %cvf_hash = (
  'Bad' => 'Handles bad data.',
  'Example' => ' $y = convert_flowing($x, $newtype);',
  'File' => 'Example.pod',
  'Module' => 'PDL::Example',
  'Ref' => 'Generic datatype data-flowing conversion function',
  'Opt' => ' CONVERTER  => \'ppmtogif\',   # explicitly specify pbm converter
 FLAGS      => \'-interlaced -transparent 0\',  # flags for converter',
  'Sig' => 'a(n), [o]b(), [t]tmp(n)',
  'Usage' => ' $y = convert_flowing($x, $newtype);
 $y = $x->convert_flowing($newtype);'
);
is_deeply $got, {
  'PDL::Example' => {
    'PDL::Example' => {
      'File' => 'Example.pod',
      'Ref' => 'Manual: does stuff'
    }
  },
  'convert_flowing' => {
    'PDL::Example' => \%cvf_hash,
  }
} or diag explain $got;

my $onldc = PDL::Doc->new_from_hash($got);
my @searched = $onldc->search('manual:',['Ref'],1);
is_deeply \@searched, [
  [
    'PDL::Example',
    'PDL::Example',
    {
      'File' => 'Example.pod',
      'Ref' => 'Manual: does stuff'
    }
  ]
] or diag explain \@searched;

undef &PDL::Doc::Perldl::screen_width;
*PDL::Doc::Perldl::screen_width = sub { 72 };
my $formatted = PDL::Doc::Perldl::format_ref(@searched);
is $formatted, "PDL::Example    P::Example  Manual: does stuff\n";

open my $pod_fh, '<', \$pod_text;
open my $func_fh, '>', \(my $func_text);
PDL::Doc::getfuncdocs('convert_flowing', $pod_fh, $func_fh);
$func_text =~ s#\n+\z#\n#;
is $func_text, $cvf_text;

open my $fh, '>', \(my $encoded_text);
PDL::Doc::encodedb($got, $fh, 'DIRNAME');
my @splitup = split "\x00", $encoded_text;
my $upfile = catfile(updir, 'Example.pod');
my %updated_hash = (%cvf_hash, File => $upfile);
is_deeply \@splitup, [
  'D',
  'PDL::Example',
    'PDL::Example',
    File => $upfile,
    Ref => "Manual: does stuff".
   "\xB1\x01convert_flowing",
    'PDL::Example',
    (map +($_=>$updated_hash{$_}), sort keys %updated_hash),
] or diag explain [map s/[^\x20-\x7F]/"\\x".sprintf "%02X", ord $&/ger, @splitup];

open $fh, '<', \$encoded_text;
my $decode_hash = PDL::Doc::decodedb($fh, 'FILENAME');
is_deeply $decode_hash, {
  'PDL::Example' => {
    'PDL::Example' => {
      'Dbfile' => 'FILENAME',
      'File' => $upfile,
      'Ref' => 'Manual: does stuff'
    }
  },
  'convert_flowing' => {
    'PDL::Example' => {
      'Dbfile' => 'FILENAME',
      %updated_hash,
    }
  }
} or diag explain $decode_hash;

my %into = (
  f1 => { 'PDL::M1' => { Ref => 'a func' } },
);
PDL::Doc::merge_hash(\%into, { f1 => { 'PDL::M2' => { Ref => 'another' } } });
is_deeply \%into, {
  f1 => {
    'PDL::M1' => { Ref => 'a func' },
    'PDL::M2' => { Ref => 'another' },
  },
};

my $m_mod_text = <<'EOF';
=head1 NAME

PDL::Matrix -- a convenience matrix class for column-major access

=head1 FUNCTIONS

EOF
my $mz_text = <<'EOF';
=head2 mzeroes, mones, msequence

=for ref

constructs a PDL::Matrix object similar to the ndarray constructors
zeroes, ones, sequence.

EOF
my $m_also_text = <<'EOF';
=head2 funcparen(), funcargs($x, \%opt)

=for ref

Has parens in title.
EOF
my $mzeroes_text = $m_mod_text . $mz_text . $m_also_text;
my $mzeroes_got = PDL::Doc::scantext($mzeroes_text, 'Matrix.pm');
is_deeply $mzeroes_got, {
  'PDL::Matrix' => {
    'PDL::Matrix' => {
      'File' => 'Matrix.pm',
      'Ref' => 'Module: a convenience matrix class for column-major access'
    }
  },
  'funcargs' => {
    'PDL::Matrix' => {
      'Crossref' => 'funcparen',
      'File' => 'Matrix.pm',
      'Module' => 'PDL::Matrix',
      'Sig' => '$x, \%opt'
    }
  },
  'funcparen' => {
    'PDL::Matrix' => {
      'File' => 'Matrix.pm',
      'Module' => 'PDL::Matrix',
      'Names' => 'funcparen,funcargs',
      'Ref' => 'Has parens in title.'
    }
  },
  'mones' => {
    'PDL::Matrix' => {
      'Crossref' => 'mzeroes',
      'File' => 'Matrix.pm',
      'Module' => 'PDL::Matrix'
    }
  },
  'msequence' => {
    'PDL::Matrix' => {
      'Crossref' => 'mzeroes',
      'File' => 'Matrix.pm',
      'Module' => 'PDL::Matrix'
    }
  },
  'mzeroes' => {
    'PDL::Matrix' => {
      'File' => 'Matrix.pm',
      'Module' => 'PDL::Matrix',
      'Names' => 'mzeroes,mones,msequence',
      'Ref' => 'constructs a PDL::Matrix object similar to the ndarray constructors
zeroes, ones, sequence.'
    }
  }
} or diag explain $mzeroes_got;
open $pod_fh, '<', \$mzeroes_text;
open $func_fh, '>', \$func_text;
PDL::Doc::getfuncdocs('msequence', $pod_fh, $func_fh);
is $func_text, $mz_text;
open $pod_fh, '<', \$mzeroes_text;
open $func_fh, '>', \$func_text;
PDL::Doc::getfuncdocs('funcparen', $pod_fh, $func_fh);
$func_text =~ s#\n+\z#\n#;
is $func_text, $m_also_text;
open $pod_fh, '<', \$mzeroes_text;
open $func_fh, '>', \$func_text;
PDL::Doc::getfuncdocs('funcargs', $pod_fh, $func_fh);
$func_text =~ s#\n+\z#\n#;
is $func_text, $m_also_text;

my $canary_text = <<EOF;
=encoding utf8

=head1 NAME

PDL::Trans - Trans stuff

=head1 FUNCTIONS

=head2 ctrsqrt

=for ref

Uses a recurrence of Bj\x{f6}rck and Hammarling.
EOF
my $canary_got = PDL::Doc::scantext(Encode::encode('UTF-8', $canary_text), 'Trans.pm');
is_deeply $canary_got, {
  'PDL::Trans' => {
    'PDL::Trans' => {
      'File' => 'Trans.pm',
      'Ref' => 'Module: Trans stuff'
    }
  },
  'ctrsqrt' => {
    'PDL::Trans' => {
      'File' => 'Trans.pm',
      'Module' => 'PDL::Trans',
      'Ref' => "Uses a recurrence of Bj\x{f6}rck and Hammarling.",
    }
  }
} or diag explain $canary_got;
open $fh, '>', \$encoded_text;
PDL::Doc::encodedb($canary_got, $fh, 'DIRNAME');
open $fh, '<', \$encoded_text;
$decode_hash = PDL::Doc::decodedb($fh, 'FILENAME');
for my $val (values %$decode_hash) { delete $_->{Dbfile} for values %$val }
is_deeply $decode_hash, $canary_got or diag explain $decode_hash;

subtest 'PDL::Doc::Perldl helpers' => sub {
  is PDL::Doc::Perldl::shortmod('PDL::Core'), 'P::Core', 'shortmod shortens PDL:: prefix';
  is PDL::Doc::Perldl::shortmod('Other::Mod'), 'Other::Mod', 'shortmod leaves non-PDL prefix';

  my $ind = PDL::Doc::Perldl::allindent("line1\nline2", 4);
  like $ind, qr/^    line1\n    line2/m, 'allindent indents every line';

  my $hdr_out = '';
  open my $hfh, '>', \$hdr_out or die "open scalar: $!";
  PDL::Doc::Perldl::multimatch_header(
    [ [ 'sum', 'file.pm', { Module => 'PDL::Ufunc' } ], [ 'sumover', 'file.pm', { Module => 'PDL::Ufunc' } ] ],
    'sum',
    $hfh,
  );
  close $hfh;
  like $hdr_out, qr/MULTIPLE MATCHES FOR HELP TOPIC 'sum'/, 'multimatch_header formats header';
  like $hdr_out, qr/PDL::Ufunc/, 'multimatch_header lists module';
};

subtest 'PDL::Doc scantree, savedb, search, and funcdocs' => sub {
  require File::Temp;
  my $dir = File::Temp::tempdir('PPdoc_XXXXXX', TMPDIR => 1, CLEANUP => 1);
  my $mod_dir = catfile($dir, 'PDL');
  mkdir $mod_dir or die "mkdir $mod_dir: $!";
  my $pm = catfile($mod_dir, 'SampleDoc.pm');
  open my $pmfh, '>', $pm or die "open $pm: $!";
  print {$pmfh} <<'EOF';
package PDL::SampleDoc;

=head1 NAME

PDL::SampleDoc - sample module for PDL::Doc testing

=head1 FUNCTIONS

=head2 frobnicate

=for sig

  Signature: (a(n); [o]b(n))

=for ref

Frobnicate an ndarray in a test-friendly way.

=cut

sub frobnicate { $_[0] }
1;
EOF
  close $pmfh;

  my $dbfile = catfile($dir, 'pdldoc.db');
  my $doc = PDL::Doc->new();
  $doc->scantree($dir, 0);
  $doc->savedb($dbfile);
  ok -f $dbfile, 'savedb created database file';

  my $doc2 = PDL::Doc->new($dbfile);
  my @m = $doc2->search('frobnicate', [ 'Name' ], 1);
  is $m[0]->[0], 'frobnicate', 'search finds frobnicate by Name';
  my @rm = $doc2->search('test-friendly', [ 'Ref' ], 1);
  ok scalar(@rm) >= 1, 'search finds frobnicate by Ref';

  my $out = '';
  open my $ofh, '>', \$out or die "open scalar: $!";
  $doc2->funcdocs('frobnicate', 'PDL::SampleDoc', $ofh);
  close $ofh;
  like $out, qr/frobnicate/, 'funcdocs outputs documentation';
  like $out, qr/Signature/, 'funcdocs includes Signature';
};

done_testing;
