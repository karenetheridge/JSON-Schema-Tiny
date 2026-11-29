# vim: set ft=perl ts=8 sts=2 sw=2 tw=100 et :
use strict;
use warnings;

# autovivification is only a develop prereq: without AUTHOR_TESTING, the module must load and
# evaluate on a system that does not have it installed.
BEGIN {
  delete $ENV{AUTHOR_TESTING};
  unshift @INC, sub {
    die "Can't locate autovivification.pm in \@INC (hidden by this test)\n"
      if $_[1] eq 'autovivification.pm';
    return;
  };
}

use Test::More 0.88;
use JSON::Schema::Tiny 'evaluate';

ok(!exists $INC{'autovivification.pm'}, 'autovivification was not loaded');

my $schema = {
  '$defs' => { str => { type => 'string' } },
  properties => { foo => { '$ref' => '#/$defs/str' } },
};

is(evaluate({ foo => 'bar' }, $schema)->{valid}, 1, 'valid data evaluates as valid');
is(evaluate({ foo => 1 }, $schema)->{valid}, 0, 'invalid data evaluates as invalid');

done_testing;
