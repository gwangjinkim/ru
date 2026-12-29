# From GNU R's own test scripts: xngettext parse lit.
tryCatch(parse(text=strrep("{",50)), error=function(e) print(class(e)))
tryCatch(parse(text=strrep("(",49)), error=function(e) print(class(e)))
tryCatch(parse(text=strrep("a[",50)), error=function(e) print(class(e)))
