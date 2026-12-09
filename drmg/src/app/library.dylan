Module: dylan-user
Synopsis: Module and library definition for executable application

define library drmg-app
  use common-dylan;
  use drmg;
  use io, import: { format-out };
end library;

define module drmg-app
  use common-dylan;
  use format-out;
  use drmg;
end module;
