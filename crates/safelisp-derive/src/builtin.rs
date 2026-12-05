use proc_macro2::{Span, TokenStream};
use quote::{format_ident, quote};
use syn::{
  spanned::Spanned, FnArg, GenericArgument, ItemFn, LitStr, Pat, PathArguments, ReturnType, Type,
};

pub(crate) fn expand(attr: TokenStream, mut function: ItemFn) -> syn::Result<TokenStream> {
  let mut module = None;
  let mut name = None;
  let mut restartable = false;
  let parser = syn::meta::parser(|meta| {
    if meta.path.is_ident("restartable") {
      if restartable {
        return Err(meta.error("duplicate restartable option"));
      }
      restartable = true;
      return Ok(());
    }
    let slot = if meta.path.is_ident("module") {
      &mut module
    } else if meta.path.is_ident("name") {
      &mut name
    } else {
      return Err(meta.error("expected module, name or restartable"));
    };
    if slot.is_some() {
      return Err(meta.error("duplicate builtin option"));
    }
    *slot = Some(meta.value()?.parse::<LitStr>()?);
    Ok(())
  });
  syn::parse::Parser::parse2(parser, attr)?;
  let sig = &mut function.sig;
  let ident = &sig.ident;
  let module = module.ok_or_else(|| syn::Error::new(ident.span(), "expected module = \"...\""))?;
  let name = name.unwrap_or_else(|| LitStr::new(&ident.to_string(), ident.span()));
  if sig.constness.is_some()
    || sig.asyncness.is_some()
    || sig.unsafety.is_some()
    || sig.abi.is_some()
    || !sig.generics.params.is_empty()
    || sig.generics.where_clause.is_some()
    || sig.variadic.is_some()
  {
    return Err(syn::Error::new_spanned(
      &sig,
      "expected an ordinary non-generic function",
    ));
  }
  let result_type = result_type(&sig.output)?;
  let mut captures = Vec::new();
  let mut params = Vec::new();
  let mut raw_args = Vec::new();
  let mut call_args = Vec::new();
  let mut decode_args = Vec::new();
  let mut has_context = false;
  let ctx = format_ident!("__safelisp_ctx", span = Span::mixed_site());
  for arg in &mut sig.inputs {
    let FnArg::Typed(arg) = arg else {
      return Err(syn::Error::new_spanned(
        arg,
        "builtin methods cannot take self",
      ));
    };
    let ty = &arg.ty;
    let is_marker =
      |attr: &syn::Attribute| attr.path().is_ident("capture") || attr.path().is_ident("context");
    if let Some(i) = arg.attrs.iter().position(is_marker) {
      let marker = arg.attrs.remove(i);
      marker.meta.require_path_only()?;
      if let Some(extra) = arg.attrs.iter().find(|attr| is_marker(attr)) {
        return Err(syn::Error::new_spanned(
          extra,
          "expected one builtin parameter attribute",
        ));
      }
      if marker.path().is_ident("context") {
        if has_context {
          return Err(syn::Error::new_spanned(
            marker,
            "expected only one context parameter",
          ));
        }
        has_context = true;
        call_args.push(quote!(#ctx));
        continue;
      }
      let Pat::Ident(pat) = arg.pat.as_ref() else {
        return Err(syn::Error::new_spanned(
          &arg.pat,
          "expected a named capture",
        ));
      };
      let Type::Reference(reference) = ty.as_ref() else {
        return Err(syn::Error::new_spanned(
          ty,
          "a capture must be a shared reference",
        ));
      };
      if reference.mutability.is_some() {
        return Err(syn::Error::new_spanned(
          ty,
          "a capture must be a shared reference",
        ));
      }
      let capture = format_ident!("__capture_{}", pat.ident, span = Span::mixed_site());
      let capture_ty = &reference.elem;
      captures.push(quote!(#capture: #capture_ty));
      call_args.push(quote!(&#capture));
    } else {
      let raw = format_ident!("__arg_{}", params.len(), span = Span::mixed_site());
      decode_args
        .push(quote!(let #raw = <#ty as ::safelisp::SafelispValue>::from_value(#ctx, *#raw)?;));
      call_args.push(quote!(#raw));
      raw_args.push(raw);
      params.push(quote!(<#ty as ::safelisp::SafelispValue>::sl_signature()));
    }
  }
  let arity = u16::try_from(params.len())
    .map_err(|_| syn::Error::new(ident.span(), "too many builtin parameters"))?;
  let attrs = std::mem::take(&mut function.attrs);
  let cfg_attrs = attrs
    .iter()
    .filter(|attr| attr.path().is_ident("cfg") || attr.path().is_ident("cfg_attr"));
  let vis = std::mem::replace(&mut function.vis, syn::Visibility::Inherited);
  let handler = format_ident!("__safelisp_handler", span = Span::mixed_site());
  let factory = sig.ident.clone();
  let spec = format_ident!("{}_spec", factory);
  let spec_doc = format!("Return the compile-time declaration for [`{factory}`].");
  sig.ident = handler.clone();
  let on_handler_error = if restartable {
    quote!()
  } else {
    quote!(.map_err(::safelisp::HostError::into_runtime))
  };
  Ok(quote! {
    #(#cfg_attrs)*
    #[doc = #spec_doc]
    #vis fn #spec() -> ::safelisp::BuiltinSpec {
      ::safelisp::BuiltinSpec::new(#module, #name, Some(#arity),
        ::safelisp::sig(&[], vec![#(#params),*], None,
          <#result_type as ::safelisp::SafelispValue>::sl_signature()))
    }

    #(#attrs)*
    #vis fn #factory(#(#captures),*) -> ::safelisp::Builtin {
      #function
      #spec().with_restartable_handler(
        move |#ctx, args| {
          let [#(#raw_args),*] = args else {
            return Err(format!("{}::{} expects {} arguments", #module, #name, #arity).into());
          };
          #(#decode_args)*
          let outcome: ::core::result::Result<_, ::safelisp::HostError> = #handler(#(#call_args),*);
          let result = outcome #on_handler_error ?;
          ::safelisp::SafelispValue::to_value(&result, #ctx)
            .map_err(::safelisp::HostError::into_runtime)
        },
      )
    }
  })
}

fn result_type(output: &ReturnType) -> syn::Result<Type> {
  let invalid = || syn::Error::new(output.span(), "expected Result<T, HostError>");
  let ReturnType::Type(_, ty) = output else {
    return Err(invalid());
  };
  let Type::Path(path) = ty.as_ref() else {
    return Err(invalid());
  };
  let result = path
    .path
    .segments
    .last()
    .filter(|s| s.ident == "Result")
    .ok_or_else(invalid)?;
  let PathArguments::AngleBracketed(args) = &result.arguments else {
    return Err(invalid());
  };
  match args.args.first() {
    Some(GenericArgument::Type(ok)) => Ok(ok.clone()),
    _ => Err(invalid()),
  }
}
