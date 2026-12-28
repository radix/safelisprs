use proc_macro2::TokenStream;
use quote::{format_ident, quote};
use syn::{
  parse::{Parse, ParseStream},
  Expr, FnArg, Ident, ItemFn, Lit, LitStr, Meta, Pat, Token,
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
  let mut description = Vec::new();
  for attr in &function.attrs {
    let Meta::NameValue(meta) = &attr.meta else {
      continue;
    };
    if !meta.path.is_ident("doc") {
      continue;
    }
    if !description.is_empty() {
      description.push(quote!("\n"));
    }
    match &meta.value {
      Expr::Lit(expr) => {
        let Lit::Str(text) = &expr.lit else {
          return Err(syn::Error::new_spanned(
            &meta.value,
            "builtin documentation must be a string",
          ));
        };
        // Rust desugars each `///` line to a doc attribute. Remove its
        // conventional leading space, not the indentation or line breaks.
        let value = text.value();
        let value = value.strip_prefix(' ').unwrap_or(&value);
        description.push(quote!(#value));
      }
      // Let the compiler expand expressions such as include_str!() and
      // concat!() to string literals, just as it does for Rust's own docs.
      expression => description.push(quote!(#expression)),
    }
  }
  let description = quote!(::core::concat!(#(#description),*));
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
