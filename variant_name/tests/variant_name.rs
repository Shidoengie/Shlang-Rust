use variant_name::VariantName;

#[derive(VariantName)]
enum Example {
	Default,
	#[name = "custom name"]
	Custom,
	#[name = "_"]
	Underscore,
	#[name = "tuple"]
	Tuple(u32),
	#[name = "struct"]
	Struct { value: u32 },
}

#[test]
fn uses_default_and_custom_variant_names() {
	assert_eq!(Example::Default.variant_name(), "Default");
	assert_eq!(Example::Custom.variant_name(), "custom name");
	assert_eq!(Example::Underscore.variant_name(), "_");
	assert_eq!(Example::Tuple(1).variant_name(), "tuple");
	assert_eq!(Example::Struct { value: 1 }.variant_name(), "struct");
}
