use proc_macro::TokenStream;
use quote::quote;
use syn::{
	Data, DeriveInput, Expr, ExprLit, Fields, Lit, LitStr, Meta, MetaNameValue, Variant,
	parse_macro_input,
};

fn variant_name(variant: &Variant) -> syn::Result<Option<LitStr>> {
	let mut names = variant.attrs.iter().filter(|attr| attr.path().is_ident("name"));
	let Some(attr) = names.next() else {
		return Ok(None);
	};

	if let Some(duplicate) = names.next() {
		return Err(syn::Error::new_spanned(
			duplicate,
			"duplicate #[name = \"...\"] attribute",
		));
	}

	match &attr.meta {
		Meta::NameValue(MetaNameValue {
			value:
				Expr::Lit(ExprLit {
					lit: Lit::Str(name),
					..
				}),
			..
		}) => Ok(Some(name.clone())),
		_ => Err(syn::Error::new_spanned(
			attr,
			"#[name] must be a string value, for example #[name = \"custom_name\"]",
		)),
	}
}

#[proc_macro_derive(VariantName, attributes(name))]
pub fn derive_variant_name(input: TokenStream) -> TokenStream {
	let input = parse_macro_input!(input as DeriveInput);
	let name = &input.ident;
	let data = match &input.data {
		Data::Enum(data) => data,
		_ => {
			return syn::Error::new_spanned(name, "VariantName can only be derived for enums")
				.to_compile_error()
				.into();
		}
	};
	let mut arm_tokens = Vec::new();
	for variant in &data.variants {
		let var_ident = &variant.ident;
		let var_name = match variant_name(variant) {
			Ok(Some(name)) => name,
			Ok(None) => LitStr::new(&var_ident.to_string(), var_ident.span()),
			Err(error) => return error.to_compile_error().into(),
		};

		let arm = match &variant.fields {
			Fields::Unit => quote! { #name::#var_ident => #var_name },
			Fields::Unnamed(_) => quote! { #name::#var_ident(..) => #var_name },
			Fields::Named(_) => quote! { #name::#var_ident { .. } => #var_name },
		};
		arm_tokens.push(arm);
	}

	// Handle generic types on the enum (e.g., MyEnum<T>)
	let (impl_generics, ty_generics, where_clause) = input.generics.split_for_impl();

	// Generate the impl block
	let expanded = quote! {
		impl #impl_generics #name #ty_generics #where_clause {
			/// Returns the name of the enum variant as a static string slice.
			pub fn variant_name(&self) -> &'static str {
				match self {
					#(#arm_tokens,)*
				}
			}
		}
	};

	TokenStream::from(expanded)
}
