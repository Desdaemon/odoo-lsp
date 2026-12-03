use super::{Type, class};
use crate::index::_R;
use crate::model::ModelName;

pub static FORM_METHODS: phf::Set<&str> = phf::phf_set!("new", "edit", "save");

pub enum MemberType {
	SameModel,
	Class(&'static str),
	ListOf(&'static str),
	Model(&'static str),
	ClassesByName(&'static str),
}

impl MemberType {
	fn type_on_model(&self, model: ModelName) -> Type {
		match self {
			MemberType::SameModel => Type::Model(_R(model).into()),
			MemberType::Class(qualified_name) => _C!(*qualified_name),
			MemberType::ListOf(qualified_name) => _C!(class::LIST, _T!(_C!(*qualified_name))),
			MemberType::Model(model) => Type::Model((*model).into()),
			MemberType::ClassesByName(qualified_name) => {
				_C!(class::DICT, _T!(_C!(class::STR)), _T!(_C!(*qualified_name)))
			}
		}
	}
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct Series(pub u16, pub u16);

impl core::fmt::Debug for Series {
	fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
		write!(f, "{}.{}", self.0, self.1)
	}
}

pub enum Availability {
	Always,
	Added(Series),
	Removed(Series, &'static str),
}

impl Availability {
	pub fn available_in_series(&self, series: Series) -> bool {
		match self {
			Availability::Always => true,
			Availability::Added(first) => series >= *first,
			Availability::Removed(absent, _) => series < *absent,
		}
	}
}

pub enum RecordsetMember {
	Property(MemberType),
	Method(MemberType),
	FromArguments,
}

#[rustfmt::skip]
pub static RECORDSET_MEMBERS: phf::Map<&str, (Availability, RecordsetMember)> = phf::phf_map! {
	"browse" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"concat" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"copy" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"create" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"ensure_one" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"exists" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"filtered" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"filtered_domain" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"search" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"search_fetch" => (Availability::Added(Series(17, 0)), RecordsetMember::Method(MemberType::SameModel)),
	"sorted" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"sudo" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"union" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"with_company" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"with_context" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"with_env" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"with_prefetch" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"with_user" => (Availability::Always, RecordsetMember::Method(MemberType::SameModel)),
	"search_count" => (Availability::Always, RecordsetMember::Method(MemberType::Class(class::INT))),
	"_where_calc" => (Availability::Removed(Series(19, 0), "_search"), RecordsetMember::Method(MemberType::Class(class::QUERY))),
	"flush_model" => (Availability::Always, RecordsetMember::Method(MemberType::Class(class::NONE))),
	"_read" => (Availability::Removed(Series(17, 0), "fetch"), RecordsetMember::Method(MemberType::Class(class::NONE))),
	"unlink" => (Availability::Always, RecordsetMember::Method(MemberType::Class(class::BOOL))),
	"write" => (Availability::Always, RecordsetMember::Method(MemberType::Class(class::BOOL))),
	"default_get" => (Availability::Always, RecordsetMember::Method(MemberType::Class(class::DICT))),
	"fields_get" => (Availability::Always, RecordsetMember::Method(MemberType::Class(class::DICT))),
	"grouped" => (Availability::Always, RecordsetMember::FromArguments),
	"mapped" => (Availability::Always, RecordsetMember::FromArguments),
	"read" => (Availability::Always, RecordsetMember::FromArguments),
	"read_group" => (Availability::Always, RecordsetMember::FromArguments),
	"_read_group" => (Availability::Always, RecordsetMember::FromArguments),
	"search_read" => (Availability::Always, RecordsetMember::FromArguments),
	"id" => (Availability::Always, RecordsetMember::Property(MemberType::Class(class::ID))),
	"ids" => (Availability::Always, RecordsetMember::Property(MemberType::ListOf(class::ID))),
	"display_name" => (Availability::Always, RecordsetMember::Property(MemberType::Class(class::STR))),
	"create_date" => (Availability::Always, RecordsetMember::Property(MemberType::Class(class::DATETIME))),
	"write_date" => (Availability::Always, RecordsetMember::Property(MemberType::Class(class::DATETIME))),
	"create_uid" => (Availability::Always, RecordsetMember::Property(MemberType::Model("res.users"))),
	"write_uid" => (Availability::Always, RecordsetMember::Property(MemberType::Model("res.users"))),
	"pool" => (Availability::Always, RecordsetMember::Property(MemberType::Class(class::REGISTRY))),
	"_origin" => (Availability::Always, RecordsetMember::Property(MemberType::SameModel)),
	"_name" => (Availability::Always, RecordsetMember::Property(MemberType::Class(class::STR))),
	"_table" => (Availability::Always, RecordsetMember::Property(MemberType::Class(class::STR))),
	"_description" => (Availability::Always, RecordsetMember::Property(MemberType::Class(class::STR))),
	"_fields" => (Availability::Always, RecordsetMember::Property(MemberType::ClassesByName(class::FIELD))),
};

pub(super) fn recordset_member_in_series(name: &str, series: Option<Series>) -> Option<&'static RecordsetMember> {
	let (availability, member) = RECORDSET_MEMBERS.get(name)?;
	series
		.is_none_or(|series| availability.available_in_series(series))
		.then_some(member)
}

pub(super) fn recordset_member(model: ModelName, member: &str, series: Option<Series>) -> Option<Type> {
	match recordset_member_in_series(member, series)? {
		RecordsetMember::Property(member_type) => Some(member_type.type_on_model(model)),
		RecordsetMember::Method(_) | RecordsetMember::FromArguments => {
			Some(Type::Method(_T!(Type::Model(_R(model).into())), member.into()))
		}
	}
}

pub(super) fn recordset_call(model: ModelName, method: &str, series: Option<Series>) -> Option<Type> {
	match recordset_member_in_series(method, series)? {
		RecordsetMember::Method(member_type) => Some(member_type.type_on_model(model)),
		RecordsetMember::Property(_) | RecordsetMember::FromArguments => None,
	}
}
