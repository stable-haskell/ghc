{
module Tok (alexScanTokens) where
}
%wrapper "basic"
$white = [\t\n\r\ ]
tokens :-
  $white+ ;
  [a-z]+ { \s -> s }
{
}
