Module: dylan-user

define library drmg-test-suite
  use common-dylan;
  use testworks;
  use drmg;
end library;

define module drmg-test-suite
  use common-dylan;
  use testworks;
  use drmg;
  use drmg-impl;
end module;
