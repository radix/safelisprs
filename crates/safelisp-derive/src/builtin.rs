use proc_macro2::TokenStream;
use quote::{format_ident, quote};
use syn::{
  parse::{Parse, ParseStream},
  FnArg, Ident, ItemFn, LitStr, Pat, Token,
};

struct Options {
  module: LitStr,
  name: LitStr,
  restartable: bool,
}

impl Parse for Options {
  fn parse(input: ParseStream<'_>) -> syn::Result<Self> {
    let module = input.parse()?;
    input.parse::<Token![,]>()?;
    let name = input.parse()?;
    let restartable = if input.is_empty() {
      false
    } else {
      input.parse::<Token![,]>()?;
      let option: Ident = input.parse()?;
      if option != "restartable" {
        return Err(syn::Error::new_spanned(option, "expected restartable"));
      }
      true
    };
    Ok(Self {
      module,
      name,
      restartable,
    })
  }
}

pub(super) fn expand(attributes: TokenStream, item: TokenStream) -> syn::Result<TokenStream> {
  let Options {
    module,
    name,
    restartable,
  } = syn::parse2(attributes)?;
  let function: ItemFn = syn::parse2(item)?;
  let handler = &function.sig.ident;
  let visibility = &function.vis;
  let registration = format_ident!("{handler}_builtin");
  let description = super::doc_description(&function.attrs)?;
  let parameters = function
    .sig
    .inputs
    .iter()
    .map(|arg| match arg {
      FnArg::Typed(arg) => match &*arg.pat {
        Pat::Ident(name) => Ok(name.ident.to_string()),
        pattern => Err(syn::Error::new_spanned(
          pattern,
          "builtin arguments must have names",
        )),
      },
      _ => Err(syn::Error::new_spanned(
        arg,
        "builtin must be a free function",
      )),
    })
    .collect::<syn::Result<Vec<_>>>()?;
  let wrapped = if restartable {
    quote!(::safelisp::Restartable(#handler))
  } else {
    quote!(#handler)
  };
  Ok(quote! {
    #function
    /// Construct the registered builtin with its inferred signature and documentation.
    #visibility fn #registration() -> ::safelisp::Builtin {
      ::safelisp::IntoDocumentedBuiltin::into_documented_builtin(
        (#module, #name, #wrapped),
        [#(#parameters),*],
        #description,
      )
    }
  })
}
