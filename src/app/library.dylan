Module: dylan-user
Synopsis: Module and library definition for executable application

define library asgn8-app
  use common-dylan;
  use testworks;
  use asgn8;
  use io;
end library;

define module asgn8-app
  use common-dylan;
  use testworks;
  use format-out;
  use format;
  use asgn8;
end module;
