hello = Alohomora
hello-human = Alohomora { $human-name }
kitten = Gatitooo
animals =
  .cat = Gato
  .kitten = Un { -kitten }
  .dog = Perro

opening-brace = This message features an opening curly brace: {"{"}.
closing-brace = This message features a closing curly brace: {"}"}.

blank-is-removed =     This message starts with no blanks.
blank-is-preserved = {"    "}This message starts with 4 spaces.

emails = { $count ->
    [0] You have no unread emails.
    [one] You have one unread email.
   *[other] You have { $count } unread emails.
}

gender = { $gender ->
    [male] He
    [female] She
   *[other] They
}
