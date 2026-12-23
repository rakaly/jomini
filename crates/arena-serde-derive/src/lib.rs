use proc_macro::{Span, TokenStream};
use quote::{ToTokens, format_ident, quote};
use syn::{
    Data, DeriveInput, Fields, LifetimeParam, Lit, Meta, Type, ext::IdentExt, parse_macro_input,
};

#[proc_macro_derive(ArenaDeserialize, attributes(arena))]
pub fn derive_arena_deserialize(input: TokenStream) -> TokenStream {
    let input = parse_macro_input!(input as DeriveInput);

    match expand_arena_deserialize(&input) {
        Ok(tokens) => tokens,
        Err(err) => err.to_compile_error().into(),
    }
}

fn expand_arena_deserialize(input: &DeriveInput) -> syn::Result<TokenStream> {
    let name = &input.ident;
    let data = &input.data;

    match data {
        Data::Struct(data_struct) => match &data_struct.fields {
            Fields::Named(fields) => {
                expand_struct_with_named_fields(name, &input.generics, &fields.named)
            }
            Fields::Unnamed(fields) => {
                expand_struct_with_unnamed_fields(name, &input.generics, &fields.unnamed)
            }
            Fields::Unit => expand_unit_struct(name, &input.generics),
        },
        Data::Enum(data_enum) => expand_enum(input, name, data_enum),
        Data::Union(_) => Err(syn::Error::new_spanned(
            input,
            "ArenaDeserialize does not support unions",
        )),
    }
}

fn expand_struct_with_named_fields(
    name: &syn::Ident,
    generics: &syn::Generics,
    fields: &syn::punctuated::Punctuated<syn::Field, syn::Token![,]>,
) -> syn::Result<TokenStream> {
    let field_info: Vec<FieldInfo> = fields
        .iter()
        .map(parse_field_attributes)
        .collect::<syn::Result<Vec<_>>>()?;

    let name_str = name.unraw().to_string();
    let ImplGenerics {
        arena_lifetime,
        impl_generics,
        de_impl_generics,
        impl_ty_generics,
        ty_generics,
        where_clause,
    } = ImplGenerics::new(generics);

    // Generate field enum variants
    let field_enums: Vec<_> = field_info
        .iter()
        .enumerate()
        .map(|(i, _info)| {
            let variant_name = format_ident!("Field{}", i);
            quote! { #variant_name }
        })
        .collect();

    // Generate field name array for deserialization
    let field_names: Vec<_> = field_info.iter().map(|info| &info.name).collect();

    // Generate field enum match patterns
    let field_enum_match: Vec<_> = field_info
        .iter()
        .enumerate()
        .flat_map(|(i, info)| {
            let variant_name = format_ident!("Field{}", i);
            let field_name = &info.name;
            let mut matches =
                vec![quote! { #field_name => ::core::result::Result::Ok(__Field::#variant_name) }];

            // Add aliases
            for alias in &info.aliases {
                matches
                    .push(quote! { #alias => ::core::result::Result::Ok(__Field::#variant_name) });
            }

            matches
        })
        .collect();

    // Generate field initialization for the visitor
    let field_initializations: Vec<_> = field_info
        .iter()
        .map(|info| {
            let field_name = &info.ident;
            if info.duplicated {
                quote! {
                    let mut #field_name = ::arena_serde::ArenaVec::new_in(__allocator);
                }
            } else {
                quote! {
                    let mut #field_name = ::core::option::Option::None;
                }
            }
        })
        .collect();

    // Generate field handling using enum variants
    let field_handling: Vec<_> = field_info
        .iter()
        .enumerate()
        .map(|(i, info)| -> syn::Result<_> {
            let field_name = &info.ident;
            let field_type = &info.ty;
            let field_str = &info.name;
            let variant_name = format_ident!("Field{}", i);

            if info.duplicated {
                if info.deserialize_with.is_some() {
                    return Err(syn::Error::new_spanned(
                        &info.ident,
                        "duplicated attribute cannot be combined with deserialize_with",
                    ));
                }
                if !is_slice_reference(field_type, &arena_lifetime) {
                    return Err(syn::Error::new_spanned(
                        field_type,
                        "duplicated attribute requires a slice reference field like &'arena [T]",
                    ));
                }
                let element_type = get_slice_element_type(field_type).ok_or_else(|| {
                    syn::Error::new_spanned(
                        field_type,
                        "duplicated attribute requires a slice element type",
                    )
                })?;

                Ok(quote! {
                    __Field::#variant_name => {
                        #field_name.push(
                            __map.next_value_seed(
                                ::arena_serde::ArenaSeed::<#element_type>::new(__allocator)
                            )?
                        );
                    }
                })
            } else {
                let deserialize_logic = if let Some(deserialize_with) = &info.deserialize_with {
                    quote! {
                        #field_name = ::core::option::Option::Some({
                            struct __FieldSeed #impl_generics #where_clause {
                                allocator: &#arena_lifetime ::arena_serde::Arena,
                                marker: ::core::marker::PhantomData<fn() -> #name #ty_generics>,
                            }

                            impl #de_impl_generics ::serde::de::DeserializeSeed<'__de> for __FieldSeed #impl_ty_generics #where_clause {
                                type Value = #field_type;

                                fn deserialize<__D>(self, __deserializer: __D) -> ::core::result::Result<Self::Value, __D::Error>
                                where
                                    __D: ::serde::Deserializer<'__de>,
                                {
                                    #deserialize_with(__deserializer, self.allocator)
                                }
                            }

                            __map.next_value_seed(__FieldSeed {
                                allocator: __allocator,
                                marker: ::core::marker::PhantomData::<fn() -> #name #ty_generics>,
                            })?
                        });
                    }
                } else {
                    // Every field goes through ArenaDeserialize. Owned types
                    // implement it by forwarding to Deserialize.
                    quote! {
                        #field_name = ::core::option::Option::Some(__map.next_value_seed(
                            ::arena_serde::ArenaSeed::<#field_type>::new(__allocator)
                        )?);
                    }
                };

                Ok(quote! {
                    __Field::#variant_name => {
                        if #field_name.is_some() {
                            return ::core::result::Result::Err(::serde::de::Error::duplicate_field(#field_str));
                        }
                        #deserialize_logic
                    }
                })
            }
        })
        .collect::<syn::Result<Vec<_>>>()?;

    // Generate field extraction with defaults
    let field_extractions: Vec<_> = field_info
        .iter()
        .map(|info| {
            let field_name = &info.ident;
            let field_str = &info.name;
            if let (true, Some(DefaultFallback::Path(path))) = (info.duplicated, &info.default) {
                quote! {
                    let #field_name = if #field_name.is_empty() {
                        #path()
                    } else {
                        #field_name.into_bump_slice()
                    };
                }
            } else if info.duplicated {
                quote! {
                    let #field_name = #field_name.into_bump_slice();
                }
            } else if let Some(DefaultFallback::Path(path)) = &info.default {
                quote! {
                    let #field_name = #field_name.unwrap_or_else(#path);
                }
            } else if info.default.is_some() {
                quote! {
                    let #field_name = #field_name.unwrap_or_default();
                }
            } else if is_option_type(&info.ty) {
                // For Option types without default, None is a valid value
                quote! {
                    let #field_name = #field_name.unwrap_or(::core::option::Option::None);
                }
            } else {
                quote! {
                    let #field_name = #field_name.ok_or_else(|| ::serde::de::Error::missing_field(#field_str))?;
                }
            }
        })
        .collect();

    // Generate struct construction
    let field_assignments: Vec<_> = field_info
        .iter()
        .map(|info| {
            let field_name = &info.ident;
            quote! { #field_name }
        })
        .collect();

    let output = quote! {
        impl #impl_generics ::arena_serde::ArenaDeserialize<#arena_lifetime> for #name #ty_generics #where_clause {
            fn deserialize_in_arena<'__de, __D>(
                __deserializer: __D,
                __allocator: &#arena_lifetime ::arena_serde::Arena,
            ) -> ::core::result::Result<Self, __D::Error>
            where
                __D: ::serde::Deserializer<'__de>,
            {
                #[allow(non_camel_case_types)]
                enum __Field {
                    #(#field_enums,)*
                    __ignore,
                }

                struct __FieldVisitor;

                impl<'__de> ::serde::de::Visitor<'__de> for __FieldVisitor {
                    type Value = __Field;

                    fn expecting(&self, __formatter: &mut ::core::fmt::Formatter) -> ::core::fmt::Result {
                        __formatter.write_str("field identifier")
                    }

                    fn visit_str<__E>(self, __value: &str) -> ::core::result::Result<Self::Value, __E>
                    where
                        __E: ::serde::de::Error,
                    {
                        match __value {
                            #(#field_enum_match,)*
                            _ => ::core::result::Result::Ok(__Field::__ignore),
                        }
                    }
                }

                impl<'__de> ::serde::Deserialize<'__de> for __Field {
                    #[inline]
                    fn deserialize<__D>(__deserializer: __D) -> ::core::result::Result<Self, __D::Error>
                    where
                        __D: ::serde::Deserializer<'__de>,
                    {
                        __deserializer.deserialize_identifier(__FieldVisitor)
                    }
                }

                // Items cannot use the generics of the impl around them, so
                // the visitor declares them again.
                struct __Visitor #impl_generics #where_clause {
                    allocator: &#arena_lifetime ::arena_serde::Arena,
                    marker: ::core::marker::PhantomData<fn() -> #name #ty_generics>,
                }

                impl #de_impl_generics ::serde::de::Visitor<'__de> for __Visitor #impl_ty_generics #where_clause {
                    type Value = #name #ty_generics;

                    fn expecting(&self, __formatter: &mut ::core::fmt::Formatter) -> ::core::fmt::Result {
                        __formatter.write_str(::core::concat!("struct ", #name_str))
                    }

                    fn visit_map<__A>(self, mut __map: __A) -> ::core::result::Result<Self::Value, __A::Error>
                    where
                        __A: ::serde::de::MapAccess<'__de>,
                    {
                        let __allocator = self.allocator;
                        #(
                            #field_initializations
                        )*

                        while let ::core::option::Option::Some(__key) = __map.next_key::<__Field>()? {
                            match __key {
                                #(#field_handling)*
                                __Field::__ignore => {
                                    // Skip unknown fields
                                    __map.next_value::<::serde::de::IgnoredAny>()?;
                                }
                            }
                        }

                        #(#field_extractions)*

                        ::core::result::Result::Ok(#name {
                            #(#field_assignments,)*
                        })
                    }
                }

                const __FIELDS: &[&str] = &[#(#field_names),*];
                __deserializer.deserialize_struct(
                    #name_str,
                    __FIELDS,
                    __Visitor {
                        allocator: __allocator,
                        marker: ::core::marker::PhantomData::<fn() -> #name #ty_generics>,
                    },
                )
            }
        }
    };

    Ok(output.into())
}

fn expand_struct_with_unnamed_fields(
    name: &syn::Ident,
    generics: &syn::Generics,
    fields: &syn::punctuated::Punctuated<syn::Field, syn::Token![,]>,
) -> syn::Result<TokenStream> {
    if fields.len() != 1 {
        return Err(syn::Error::new_spanned(
            fields,
            "Tuple structs with multiple fields are not supported",
        ));
    }

    let field = fields.first().unwrap();
    let field_type = &field.ty;
    let ImplGenerics {
        arena_lifetime,
        impl_generics,
        ty_generics,
        where_clause,
        ..
    } = ImplGenerics::new(generics);

    let output = quote! {
        impl #impl_generics ::arena_serde::ArenaDeserialize<#arena_lifetime> for #name #ty_generics #where_clause {
            fn deserialize_in_arena<'__de, __D>(
                __deserializer: __D,
                __allocator: &#arena_lifetime ::arena_serde::Arena,
            ) -> ::core::result::Result<Self, __D::Error>
            where
                __D: ::serde::Deserializer<'__de>,
            {
                <#field_type as ::arena_serde::ArenaDeserialize<#arena_lifetime>>::deserialize_in_arena(__deserializer, __allocator)
                    .map(#name)
            }
        }
    };

    Ok(output.into())
}

fn expand_unit_struct(name: &syn::Ident, generics: &syn::Generics) -> syn::Result<TokenStream> {
    let ImplGenerics {
        arena_lifetime,
        impl_generics,
        ty_generics,
        where_clause,
        ..
    } = ImplGenerics::new(generics);

    let output = quote! {
        impl #impl_generics ::arena_serde::ArenaDeserialize<#arena_lifetime> for #name #ty_generics #where_clause {
            fn deserialize_in_arena<'__de, __D>(
                __deserializer: __D,
                _allocator: &#arena_lifetime ::arena_serde::Arena,
            ) -> ::core::result::Result<Self, __D::Error>
            where
                __D: ::serde::Deserializer<'__de>,
            {
                ::serde::Deserialize::deserialize(__deserializer).map(|_: ()| #name)
            }
        }
    };

    Ok(output.into())
}

/// Expand an enum with only unit variants.
///
/// The generated impl reads a variant identifier and maps it to a variant.
/// Supported attributes:
///
/// - `#[arena(rename_all = "...")]` on the enum
/// - `#[arena(rename = "...")]` on a variant
/// - `#[arena(other)]` on one variant, which receives unknown identifiers
///
/// Enums with data-carrying variants are not supported. Write the
/// `ArenaDeserialize` impl by hand for those.
fn expand_enum(
    input: &DeriveInput,
    name: &syn::Ident,
    data_enum: &syn::DataEnum,
) -> syn::Result<TokenStream> {
    let rename_all = parse_enum_attributes(input)?;

    let mut variants = Vec::new();
    let mut other_variant: Option<syn::Ident> = None;
    for variant in &data_enum.variants {
        if !matches!(variant.fields, Fields::Unit) {
            return Err(syn::Error::new_spanned(
                variant,
                "ArenaDeserialize supports only unit variants in enums. \
                 Implement ArenaDeserialize by hand for enums that carry data.",
            ));
        }

        let attrs = parse_variant_attributes(variant)?;
        if attrs.other {
            if other_variant.is_some() {
                return Err(syn::Error::new_spanned(
                    variant,
                    "Only one variant can have the `other` attribute",
                ));
            }
            other_variant = Some(variant.ident.clone());
        }

        let serialized = attrs.rename.unwrap_or_else(|| {
            let ident = variant.ident.unraw().to_string();
            match rename_all {
                Some(rule) => rule.apply(&ident),
                None => ident,
            }
        });
        variants.push((variant.ident.clone(), serialized));
    }

    let ImplGenerics {
        arena_lifetime,
        impl_generics,
        ty_generics,
        where_clause,
        ..
    } = ImplGenerics::new(&input.generics);

    let name_str = name.unraw().to_string();
    let variant_idents: Vec<_> = variants.iter().map(|(ident, _)| ident).collect();
    let variant_names: Vec<_> = variants.iter().map(|(_, s)| s.as_str()).collect();
    let variant_bytes: Vec<_> = variants
        .iter()
        .map(|(_, s)| syn::LitByteStr::new(s.as_bytes(), Span::call_site().into()))
        .collect();
    let tags: Vec<_> = (0..variants.len())
        .map(|i| format_ident!("Variant{}", i))
        .collect();

    let unknown_arm = match &other_variant {
        Some(_) => quote! { _ => ::core::result::Result::Ok(__Variant::__Other) },
        None => quote! {
            _ => ::core::result::Result::Err(::serde::de::Error::unknown_variant(__value, __VARIANTS))
        },
    };
    let unknown_bytes_arm = match &other_variant {
        Some(_) => quote! { _ => ::core::result::Result::Ok(__Variant::__Other) },
        None => quote! {
            _ => {
                let __value = ::std::string::String::from_utf8_lossy(__value);
                ::core::result::Result::Err(::serde::de::Error::unknown_variant(&__value, __VARIANTS))
            }
        },
    };
    let other_match_arm = other_variant
        .as_ref()
        .map(|ident| quote! { __Variant::__Other => #name::#ident, });

    let output = quote! {
        impl #impl_generics ::arena_serde::ArenaDeserialize<#arena_lifetime> for #name #ty_generics #where_clause {
            fn deserialize_in_arena<'__de, __D>(
                __deserializer: __D,
                _allocator: &#arena_lifetime ::arena_serde::Arena,
            ) -> ::core::result::Result<Self, __D::Error>
            where
                __D: ::serde::Deserializer<'__de>,
            {
                const __VARIANTS: &[&str] = &[#(#variant_names),*];

                enum __Variant {
                    #(#tags,)*
                    __Other,
                }

                struct __VariantVisitor;

                impl<'__de> ::serde::de::Visitor<'__de> for __VariantVisitor {
                    type Value = __Variant;

                    fn expecting(&self, __formatter: &mut ::core::fmt::Formatter) -> ::core::fmt::Result {
                        __formatter.write_str("variant identifier")
                    }

                    fn visit_str<__E>(self, __value: &str) -> ::core::result::Result<Self::Value, __E>
                    where
                        __E: ::serde::de::Error,
                    {
                        match __value {
                            #(#variant_names => ::core::result::Result::Ok(__Variant::#tags),)*
                            #unknown_arm
                        }
                    }

                    fn visit_bytes<__E>(self, __value: &[u8]) -> ::core::result::Result<Self::Value, __E>
                    where
                        __E: ::serde::de::Error,
                    {
                        match __value {
                            #(#variant_bytes => ::core::result::Result::Ok(__Variant::#tags),)*
                            #unknown_bytes_arm
                        }
                    }
                }

                impl<'__de> ::serde::Deserialize<'__de> for __Variant {
                    fn deserialize<__D>(__deserializer: __D) -> ::core::result::Result<Self, __D::Error>
                    where
                        __D: ::serde::Deserializer<'__de>,
                    {
                        __deserializer.deserialize_identifier(__VariantVisitor)
                    }
                }

                struct __Visitor;

                impl<'__de> ::serde::de::Visitor<'__de> for __Visitor {
                    type Value = #name;

                    fn expecting(&self, __formatter: &mut ::core::fmt::Formatter) -> ::core::fmt::Result {
                        __formatter.write_str(::core::concat!("enum ", #name_str))
                    }

                    fn visit_enum<__A>(self, data: __A) -> ::core::result::Result<Self::Value, __A::Error>
                    where
                        __A: ::serde::de::EnumAccess<'__de>,
                    {
                        let (variant, access) = ::serde::de::EnumAccess::variant::<__Variant>(data)?;
                        ::serde::de::VariantAccess::unit_variant(access)?;
                        ::core::result::Result::Ok(match variant {
                            #(__Variant::#tags => #name::#variant_idents,)*
                            #other_match_arm
                            // Unreachable when no variant is marked `other`:
                            // the identifier visitor returns an error instead.
                            #[allow(unreachable_patterns)]
                            __Variant::__Other => ::core::unreachable!(),
                        })
                    }
                }

                __deserializer.deserialize_enum(#name_str, __VARIANTS, __Visitor)
            }
        }
    };

    Ok(output.into())
}

#[derive(Clone, Copy)]
enum RenameRule {
    Lowercase,
    Uppercase,
    PascalCase,
    CamelCase,
    SnakeCase,
    ScreamingSnakeCase,
    KebabCase,
    ScreamingKebabCase,
}

impl RenameRule {
    fn parse(value: &str) -> Option<Self> {
        Some(match value {
            "lowercase" => Self::Lowercase,
            "UPPERCASE" => Self::Uppercase,
            "PascalCase" => Self::PascalCase,
            "camelCase" => Self::CamelCase,
            "snake_case" => Self::SnakeCase,
            "SCREAMING_SNAKE_CASE" => Self::ScreamingSnakeCase,
            "kebab-case" => Self::KebabCase,
            "SCREAMING-KEBAB-CASE" => Self::ScreamingKebabCase,
            _ => return None,
        })
    }

    /// Apply the rule to a variant name written in PascalCase.
    fn apply(self, variant: &str) -> String {
        match self {
            Self::Lowercase => variant.to_ascii_lowercase(),
            Self::Uppercase => variant.to_ascii_uppercase(),
            Self::PascalCase => variant.to_owned(),
            Self::CamelCase => {
                let mut chars = variant.chars();
                match chars.next() {
                    Some(first) => first.to_ascii_lowercase().to_string() + chars.as_str(),
                    None => String::new(),
                }
            }
            Self::SnakeCase => join_words(variant, '_', false),
            Self::ScreamingSnakeCase => join_words(variant, '_', true),
            Self::KebabCase => join_words(variant, '-', false),
            Self::ScreamingKebabCase => join_words(variant, '-', true),
        }
    }
}

/// Split a PascalCase name at each uppercase letter and join the words.
fn join_words(variant: &str, separator: char, upper: bool) -> String {
    let mut out = String::with_capacity(variant.len() + 4);
    for (i, ch) in variant.char_indices() {
        if ch.is_ascii_uppercase() && i > 0 {
            out.push(separator);
        }
        out.push(if upper {
            ch.to_ascii_uppercase()
        } else {
            ch.to_ascii_lowercase()
        });
    }
    out
}

fn parse_enum_attributes(input: &DeriveInput) -> syn::Result<Option<RenameRule>> {
    let mut rename_all = None;
    for attr in &input.attrs {
        if !attr.path().is_ident("arena") {
            continue;
        }
        let Meta::List(meta_list) = &attr.meta else {
            return Err(syn::Error::new_spanned(
                attr,
                "Invalid arena attribute format",
            ));
        };
        let nested = meta_list.parse_args_with(
            syn::punctuated::Punctuated::<Meta, syn::Token![,]>::parse_terminated,
        )?;
        for meta in nested {
            match &meta {
                Meta::NameValue(nv) if nv.path.is_ident("rename_all") => {
                    let syn::Expr::Lit(syn::ExprLit {
                        lit: Lit::Str(s), ..
                    }) = &nv.value
                    else {
                        return Err(syn::Error::new_spanned(
                            &nv.value,
                            "rename_all expects a string literal",
                        ));
                    };
                    rename_all =
                        Some(RenameRule::parse(&s.value()).ok_or_else(|| {
                            syn::Error::new_spanned(s, "Unknown rename_all rule")
                        })?);
                }
                _ => {
                    return Err(syn::Error::new_spanned(meta, "Unknown arena attribute"));
                }
            }
        }
    }
    Ok(rename_all)
}

struct VariantAttributes {
    rename: Option<String>,
    other: bool,
}

fn parse_variant_attributes(variant: &syn::Variant) -> syn::Result<VariantAttributes> {
    let mut rename = None;
    let mut other = false;
    for attr in &variant.attrs {
        if !attr.path().is_ident("arena") {
            continue;
        }
        let Meta::List(meta_list) = &attr.meta else {
            return Err(syn::Error::new_spanned(
                attr,
                "Invalid arena attribute format",
            ));
        };
        let nested = meta_list.parse_args_with(
            syn::punctuated::Punctuated::<Meta, syn::Token![,]>::parse_terminated,
        )?;
        for meta in nested {
            match &meta {
                Meta::NameValue(nv) if nv.path.is_ident("rename") => {
                    let syn::Expr::Lit(syn::ExprLit {
                        lit: Lit::Str(s), ..
                    }) = &nv.value
                    else {
                        return Err(syn::Error::new_spanned(
                            &nv.value,
                            "rename expects a string literal",
                        ));
                    };
                    rename = Some(s.value());
                }
                Meta::Path(path) if path.is_ident("other") => {
                    other = true;
                }
                _ => {
                    return Err(syn::Error::new_spanned(meta, "Unknown arena attribute"));
                }
            }
        }
    }
    Ok(VariantAttributes { rename, other })
}

/// The generics of the generated `ArenaDeserialize` impl.
struct ImplGenerics {
    /// The first lifetime of the type, or `'bump` when it has none.
    arena_lifetime: syn::Lifetime,
    /// The parameters of the type and the arena lifetime.
    impl_generics: proc_macro2::TokenStream,
    /// `impl_generics` and the `'__de` lifetime of the input.
    de_impl_generics: proc_macro2::TokenStream,
    /// The arguments for an item declared with `impl_generics`.
    impl_ty_generics: proc_macro2::TokenStream,
    /// The arguments for the type itself.
    ty_generics: proc_macro2::TokenStream,
    where_clause: proc_macro2::TokenStream,
}

impl ImplGenerics {
    fn new(generics: &syn::Generics) -> Self {
        let with_lifetime = |generics: &syn::Generics, lifetime: &syn::Lifetime| {
            let mut generics = generics.clone();
            let param = syn::GenericParam::Lifetime(LifetimeParam::new(lifetime.clone()));
            generics.params.insert(0, param);
            generics
        };

        let (arena_lifetime, arena_generics) = match generics.lifetimes().next() {
            Some(param) => (param.lifetime.clone(), generics.clone()),
            None => {
                let lifetime = syn::Lifetime::new("'bump", Span::call_site().into());
                let generics = with_lifetime(generics, &lifetime);
                (lifetime, generics)
            }
        };
        let de_lifetime = syn::Lifetime::new("'__de", Span::call_site().into());
        let de_generics = with_lifetime(&arena_generics, &de_lifetime);

        let (_, ty_generics, where_clause) = generics.split_for_impl();
        let (impl_generics, impl_ty_generics, _) = arena_generics.split_for_impl();
        let (de_impl_generics, _, _) = de_generics.split_for_impl();

        Self {
            arena_lifetime,
            impl_generics: quote!(#impl_generics),
            de_impl_generics: quote!(#de_impl_generics),
            impl_ty_generics: quote!(#impl_ty_generics),
            ty_generics: quote!(#ty_generics),
            where_clause: quote!(#where_clause),
        }
    }
}

/// What gives the value of a field when its key is missing.
enum DefaultFallback {
    /// `#[arena(default)]`
    Trait,
    /// `#[arena(default = "path")]`
    Path(syn::ExprPath),
}

struct FieldInfo {
    ident: syn::Ident,
    name: String,
    ty: syn::Type,
    aliases: Vec<String>,
    default: Option<DefaultFallback>,
    deserialize_with: Option<syn::Path>,
    duplicated: bool,
}

fn parse_field_attributes(field: &syn::Field) -> syn::Result<FieldInfo> {
    let mut ident = field.ident.as_ref().unwrap().clone();
    // The field is also a local variable of the impl, which must not hide a
    // function of the same name in `default = "path"`.
    ident.set_span(ident.span().resolved_at(proc_macro2::Span::mixed_site()));
    let name = ident.unraw().to_string();
    let ty = field.ty.clone();
    let mut aliases = Vec::new();
    let mut default = None;
    let mut deserialize_with = None;
    let mut duplicated = false;
    let mut set_default = |fallback, attr: &dyn ToTokens| {
        if default.replace(fallback).is_some() {
            return Err(syn::Error::new_spanned(attr, "duplicate default"));
        }
        Ok(())
    };

    for attr in &field.attrs {
        if attr.path().is_ident("arena") {
            match &attr.meta {
                Meta::List(meta_list) => {
                    let nested = meta_list.parse_args_with(
                        syn::punctuated::Punctuated::<Meta, syn::Token![,]>::parse_terminated,
                    )?;

                    for meta in nested {
                        match meta {
                            Meta::NameValue(nv) if nv.path.is_ident("alias") => {
                                if let syn::Expr::Lit(syn::ExprLit {
                                    lit: Lit::Str(s), ..
                                }) = &nv.value
                                {
                                    aliases.push(s.value());
                                }
                            }
                            Meta::Path(path) if path.is_ident("default") => {
                                set_default(DefaultFallback::Trait, &path)?;
                            }
                            Meta::NameValue(nv) if nv.path.is_ident("default") => {
                                let syn::Expr::Lit(syn::ExprLit {
                                    lit: Lit::Str(s), ..
                                }) = &nv.value
                                else {
                                    return Err(syn::Error::new_spanned(
                                        &nv.value,
                                        "default expects a string literal",
                                    ));
                                };
                                set_default(DefaultFallback::Path(s.parse()?), &nv)?;
                            }
                            Meta::NameValue(nv) if nv.path.is_ident("deserialize_with") => {
                                if let syn::Expr::Lit(syn::ExprLit {
                                    lit: Lit::Str(s), ..
                                }) = &nv.value
                                {
                                    deserialize_with =
                                        Some(syn::parse_str::<syn::Path>(&s.value())?);
                                }
                            }
                            Meta::Path(path) if path.is_ident("duplicated") => {
                                duplicated = true;
                            }
                            _ => {
                                return Err(syn::Error::new_spanned(
                                    meta,
                                    "Unknown arena attribute",
                                ));
                            }
                        }
                    }
                }
                Meta::Path(path) if path.is_ident("default") => {
                    set_default(DefaultFallback::Trait, path)?;
                }
                _ => {
                    return Err(syn::Error::new_spanned(
                        attr,
                        "Invalid arena attribute format",
                    ));
                }
            }
        }
    }

    Ok(FieldInfo {
        ident,
        name,
        ty,
        aliases,
        default,
        deserialize_with,
        duplicated,
    })
}

fn is_option_type(ty: &Type) -> bool {
    match ty {
        Type::Path(type_path) => {
            if let Some(segment) = type_path.path.segments.last() {
                segment.ident == "Option"
            } else {
                false
            }
        }
        _ => false,
    }
}

/// Check for a reference to a slice with the arena lifetime.
fn is_slice_reference(ty: &Type, arena_lifetime: &syn::Lifetime) -> bool {
    match ty {
        Type::Reference(type_ref) => {
            type_ref.lifetime.as_ref() == Some(arena_lifetime)
                && matches!(*type_ref.elem, Type::Slice(_))
        }
        _ => false,
    }
}

fn get_slice_element_type(ty: &Type) -> Option<&Type> {
    match ty {
        Type::Reference(type_ref) => {
            if let Type::Slice(slice_type) = &*type_ref.elem {
                Some(&*slice_type.elem)
            } else {
                None
            }
        }
        _ => None,
    }
}
