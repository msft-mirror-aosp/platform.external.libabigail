// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
// -*- Mode: C++ -*-
//
// Copyright (C) 2016-2026 Red Hat, Inc.
//
// Author: Dodji Seketeli

/// @file
///
/// This contains the private implementation of the suppression engine
/// of libabigail.

#ifndef __ABG_IR_PRIV_H__
#define __ABG_IR_PRIV_H__
#include "config.h"

#include <algorithm>
#include <iostream>
#include <string>
#include <sstream>
#include <mutex>
#include <atomic>
#ifdef HAS_PARALLEL_SORT_SUPPORT
#include <execution>
#endif
#include <memory>

#include "abg-hash.h"
#include "abg-corpus.h"
#include "abg-workers.h"
#include "abg-tools-utils.h"

namespace abigail
{

namespace ir
{

using std::mutex;
using std::lock_guard;
using std::recursive_mutex;
using std::atomic;
using std::string;
using std::list;
using std::unordered_set;
using std::ostringstream;
using abg_compat::optional;
using std::dynamic_pointer_cast;
using abigail::workers::queue;
using abigail::workers::task;
using abigail::workers::task_sptr;
using abigail::workers::get_number_of_available_threads;

/// The result of structural comparison of type ABI artifacts.
enum comparison_result
{
  COMPARISON_RESULT_DIFFERENT = 0,
  COMPARISON_RESULT_EQUAL = 1,
  COMPARISON_RESULT_CYCLE_DETECTED = 2,
  COMPARISON_RESULT_UNKNOWN = 3,
}; //end enum comparison_result

/// The internal representation of an integral type.
///
/// This is a "utility type" used internally to canonicalize the name
/// of fundamental integral types, so that "unsignd long" and "long
/// unsined int" end-up having the same name.
class real_type
{
public:
  /// The possible base types of integral types.  We might have
  /// forgotten many of these, so do not hesitate to add new ones.
  ///
  /// If you do add new ones, please also consider updating functions
  /// parse_base_real_type and real_type::to_string.
  enum base_type
  {
    /// The "int" base type.
    INT_BASE_TYPE,
    /// The "char" base type.
    CHAR_BASE_TYPE,
    /// The "bool" base type in C++ or "_Bool" in C11.
    BOOL_BASE_TYPE,
    /// The "double" base type.
    DOUBLE_BASE_TYPE,
    /// The "float" base type.
    FLOAT_BASE_TYPE,
    /// The "char16_t base type.
    CHAR16_T_BASE_TYPE,
    /// The "char32_t" base type.
    CHAR32_T_BASE_TYPE,
    /// The "wchar_t" base type.
    WCHAR_T_BASE_TYPE,
    SIZE_BASE_TYPE,
    SSIZE_BASE_TYPE,
    BIT_SIZE_BASE_TYPE,
    SBIT_SIZE_BASE_TYPE,
    /// The aray size type used by Clang.
    ARRAY_SIZE_BASE_TYPE
  };

  /// The modifiers of the base types above.  Several modifiers can be
  /// combined for a given base type.  The presence of modifiers is
  /// usually modelled by a bitmap of modifiers.
  ///
  /// If you add a new modifier, please consider updating functions
  /// parse_real_type_modifier and real_type::to_string.
  enum modifiers_type
  {
    NO_MODIFIER = 0,
    /// The "signed" modifier.
    SIGNED_MODIFIER = 1,
    /// The "unsigned" modier.
    UNSIGNED_MODIFIER = 1 << 1,
    /// The "short" modifier.
    SHORT_MODIFIER = 1 << 2,
    /// The "long" modifier.
    LONG_MODIFIER = 1 << 3,
    /// The "long long" modifier.
    LONG_LONG_MODIFIER = 1 << 4
  };

private:
  base_type	base_;
  modifiers_type modifiers_;

public:

  real_type();
  real_type(const string& name);
  real_type(base_type, modifiers_type);

  base_type
  get_base_type() const;

  modifiers_type
  get_modifiers() const;

  void
  set_modifiers(modifiers_type);

  bool
  operator==(const real_type&) const;

  string
  to_string(bool internal=false) const;

  operator string() const;
}; // end class real_type

real_type::modifiers_type
operator|(real_type::modifiers_type l, real_type::modifiers_type r);

real_type::modifiers_type
operator&(real_type::modifiers_type l, real_type::modifiers_type r);

real_type::modifiers_type
operator~(real_type::modifiers_type l);

real_type::modifiers_type&
operator|=(real_type::modifiers_type& l, real_type::modifiers_type r);

real_type::modifiers_type&
operator &=(real_type::modifiers_type& l, real_type::modifiers_type r);

bool
parse_real_type(const string& type_name,
		    real_type& type);

/// Private type to hold private members of @ref translation_unit
struct translation_unit::priv
{
  recursive_mutex				mutex_;
  const environment&				env_;
  corpus*					corp;
  bool						is_constructed_;
  char						address_size_;
  language					language_;
  string					path_;
  std::string					comp_dir_path_;
  std::string					abs_path_;
  location_manager				loc_mgr_;
  mutable global_scope_sptr			global_scope_;
  mutable vector<type_base_sptr>		synthesized_types_;
  type_sptr_set_type				live_fn_types_;
  mutex					live_fn_types_mutex_;
  type_maps					types_;
  recursive_mutex				types_mutex_;


  priv(const environment& env)
    : env_(env),
      corp(),
      is_constructed_(),
      address_size_(),
      language_(LANG_UNKNOWN)
  {}

  ~priv()
  {}

  type_maps&
  get_types()
  {return types_;}

  recursive_mutex&
  get_mutex()
  {return mutex_;}
}; // end translation_unit::priv

// <type_or_decl_base stuff>

/// The private data of @ref type_or_decl_base.
struct type_or_decl_base::priv
{
  mutable recursive_mutex	mutex_;
  mutable recursive_mutex	local_mutex_;
  // This holds the kind of dynamic type of particular instance.
  // Yes, this is part of the implementation of a "poor man" runtime
  // type identification.  We are doing this because profiling shows
  // that using dynamic_cast in some places is really to slow and is
  // constituting a hotspot.  This poor man's implementation made
  // things be much faster.
  atomic<enum type_or_decl_kind> kind_;
  // This holds the runtime type instance pointer of particular
  // instance.  In other words, this is the "this pointer" of the
  // dynamic type of a particular instance.
  atomic<void*>		rtti_;
  // This holds a pointer to either the type_base sub-object (if the
  // current instance is a type) or the decl_base sub-object (if the
  // current instance is a decl).  This is used by the is_decl() and
  // is_type() functions, which also show up during profiling as
  // hotspots, due to their use of dynamic_cast.
  atomic<void*>		type_or_decl_ptr_;
  mutable atomic<hashing::hashing_state> hashing_state_;
  hash_t			hash_value_;
  const environment&		env_;
  atomic<translation_unit*>	translation_unit_;
  atomic<corpus*>		corpus_;
  // The location of an artifact as seen from its input by the
  // artifact reader.  This might be different from the source
  // location advertised by the original emitter of the artifact
  // emitter.
  location			artificial_location_;
  // Flags if the current ABI artifact is artificial (i.e, *NOT*
  // generated from the initial source code, but rather either
  // artificially by the compiler or by libabigail itself).
  atomic<bool>				is_artificial_;

  atomic<offset_t>		native_offset_;

  atomic<const type_or_decl_base*> original_artefact_;

  interned_string	internal_cached_repr_;
  interned_string	cached_repr_;
  interned_string	id_;

  /// Constructor of the type_or_decl_base::priv private type.
  ///
  /// @param e the environment in which the ABI artifact was created.
  ///
  /// @param k the identifier of the runtime type of the current
  /// instance of ABI artifact.
  priv(const environment& e,
       enum type_or_decl_kind k = ABSTRACT_TYPE_OR_DECL)
    : kind_(k),
      rtti_(nullptr),
      type_or_decl_ptr_(nullptr),
      hashing_state_(hashing::HASHING_NOT_DONE_STATE),
      env_(e),
      translation_unit_(nullptr),
      corpus_(nullptr),
      is_artificial_(false),
      native_offset_(0),
      original_artefact_(nullptr)
  {}

  /// Getter of the kind of the IR node.
  ///
  /// @return the kind of the IR node.
  enum type_or_decl_kind
  kind() const
  {return kind_;}

  /// Setter of the kind of the IR node.
  ///
  /// @param k the new IR node kind.
  void
  kind (enum type_or_decl_kind k)
  {kind_ = kind_.load() | k;}

  /// Getter the hashing state of the current IR node.
  ///
  /// @return the hashing state of the current IR node.
  hashing::hashing_state
  get_hashing_state() const
  {return hashing_state_;}

  /// Setter of the hashing state of the current IR node.
  ///
  /// @param s the hashing state of the current IR node.
  void
  set_hashing_state(hashing::hashing_state s) const
  {hashing_state_ = s;}

  /// Setter of the hashing value of the current IR node.
  ///
  /// An empty value is just ignored.  Also, if the IR node is NEITHER
  /// in the hashing::HASHING_NOT_DONE_STATE nor in the
  /// hashing::HASHING_CYCLED_TYPE_STATE, then the function does
  /// nothing.
  ///
  /// @param h the new hash value.
  void
  set_hash_value(hash_t h)
  {
    std::lock_guard<recursive_mutex> lock(mutex_);
    hashing::hashing_state s = get_hashing_state();

    ABG_ASSERT(s == hashing::HASHING_NOT_DONE_STATE
	       || s & hashing::HASHING_CYCLED_TYPE_STATE
	       || s == hashing::HASHING_FINISHED_STATE);

    if (h.has_value() && (s == hashing::HASHING_NOT_DONE_STATE))
      {
	hash_value_ = h;
	set_hashing_state(hashing::HASHING_FINISHED_STATE);
      }
  }

  /// Setter of the hashing value of the current IR node.
  ///
  /// Unlike set_hash_value above, this function always sets a new
  /// hash value regardless of the hash value or of the hashing state
  /// of the IR node.
  ///
  /// @param h the new hash value.
  void
  force_set_hash_value(hash_t h)
  {
    if (h.has_value())
    {
      {
	std::lock_guard<recursive_mutex> lock(mutex_);
	hash_value_ = h;
      }
      set_hashing_state(hashing::HASHING_FINISHED_STATE);
    }
  }

  /// This is to be called right before type canonicalization happens.
  ///
  /// Currently, this clears the cache of the type representation,
  /// which is useful to speed up various type comparisons that happen
  /// during type canonicalization.
  ///
  /// The reason why the cache needs to be cleared is that what is
  /// cached likely reflects a state where the type was not yet
  /// complete, i.e, it was only partially constructed.  For instance,
  /// maybe a function type didn't yet have all its parameters, or
  /// maybe a typedef type didn't have its underlying type set yet.
  ///
  /// At the point of the invocation of this function however, we are
  /// sure that the type is completely constructed.  So let's clear
  /// the previously cached pretty string representation so that a new
  /// one can be constructed, cached, and reused.
  void
  get_ready_for_canonicalization()
  {
    std::lock_guard<recursive_mutex> lock(mutex_);
    // Right before type canonicalization, let's clear the cache of
    // pretty representation so that it can represent the current
    // final state of the type.
    internal_cached_repr_.clear();
    cached_repr_.clear();
    id_.clear();
  }
}; // end struct type_or_decl_base::priv

bool
compare_canonical_type_against_candidate(const type_base_sptr& canonical_type,
					 const type_base_sptr& candidate_type);

bool
compare_canonical_type_against_candidate(const type_base* canonical_type,
					 const type_base* candidate_type);

bool
compute_canonical_type_index(const list<type_base_sptr>&	adjacent_canonical_types,
			     const type_base_sptr		canonical_type,
			     int&				resulting_index);

bool
compare_canonical_type_against_candidate(const type_base& canonical_type,
					 const type_base& candidate_type);

void
maybe_adjust_canonical_type(const type_base_sptr& canonical,
			    const type_base_sptr& type);

type_base_sptr
candidate_matches_a_canonical_type_hash(const list<type_base_sptr>&	cncls,
					type_base&			type);

bool
type_originates_from_corpus(type_base_sptr t, corpus_sptr& c);

/// Compute the hash value of an IR node and return it.
///
/// Note that if the IR node is a non-canonicalizeable type, no hash
/// value is computed and an empty hash is returned.  Also, if the IR
/// node already has a hash value, then this function just returns it.
///
/// This is a sub-routine of the internal hashing functions defined in
/// abg-hash.cc
///
/// @param tod the IR node to compute the value for.
///
/// @return the computed hash value computed.
template<typename T>
hash_t
do_hash_value(const T& tod)
{
  if (type_base* type = is_type(&tod))
    if (is_non_canonicalized_type(type))
      // Non canonicalized types are not hashed.  They must always be
      // compared structurally.
      return hash_t();

  typename T::hash do_hash;
  hash_t h = do_hash(tod);
  return h;
}

/// Compute the hash value of an IR node and return it.
/// 
/// Note that if the IR node is a non-canonicalizeable type, no hash
/// value is computed and an empty hash is returned.  Also, if the IR
/// node already has a hash value, then this function just returns it.
///
/// This is a sub-routine of the internal hashing functions defined in
/// abg-hash.cc
///
/// @param tod the IR node to compute the value for.
///
/// @return the computed hash value computed.
template<typename T>
hash_t
do_hash_value(const T* tod)
{
  if (!tod)
    return hash_t();
  return hash_value(*tod);
}

/// Compute the hash value of an IR node and return it.
/// 
/// Note that if the IR node is a non-canonicalizeable type, no hash
/// value is computed and an empty hash is returned.  Also, if the IR
/// node already has a hash value, then this function just returns it.
///
/// This is a sub-routine of the internal hashing functions defined in
/// abg-hash.cc
///
/// @param tod the IR node to compute the value for.
///
/// @return the computed hash value computed.
template<typename T>
hash_t
do_hash_value(const shared_ptr<T>& tod)
{
  if (!tod)
    return hash_t();
  return do_hash_value(*tod);
}


/// Set the hash value of an IR node and return it.
///
/// If the IR node already has a hash value set, this function just
/// returns it.  Otherwise, the function computes a new hash value and
/// sets it to the IR node.
///
/// Note that if the IR node is a non-canonicalizeable type, no hash
/// value is computed and an empty hash is returned.
///
/// This is a sub-routine of the type_or_decl_base::hash_value()
/// virtual member functions.
///
/// @param type_or_decl the IR node to compute the value for.
///
/// @return the hash value computed and set to the IR node, or the
/// hash value the IR node already had.
template<typename T>
hash_t
set_or_get_cached_hash_value(const T& tod)
{
  hash_t h = do_hash_value(tod);
  const_cast<T&>(tod).set_hash_value(h);
  return h;
}

/// Set the hash value of an IR node and return it.
///
/// If the IR node already has a hash value set, this function just
/// returns it.  Otherwise, the function computes a new hash value and
/// sets it to the IR node.
///
/// Note that if the IR node is a non-canonicalizeable type, no hash
/// value is computed and an empty hash is returned.
///
/// This is a sub-routine of the type_or_decl_base::hash_value()
/// virtual member functions.
///
/// @param type_or_decl the IR node to compute the value for.
///
/// @return the hash value computed and set to the IR node, or the
/// hash value the IR node already had.
template<typename T>
hash_t
set_or_get_cached_hash_value(const T* artifact)
{
  if (!artifact)
    return hash_t();
  return set_or_get_cached_hash_value(*artifact);
}

// </type_or_decl_base stuff>


// <type_base definitions>

class homonym_type_group;

/// A typedef for shared pointer of @ref homonym_type_group_sptr
typedef shared_ptr<homonym_type_group> homonym_type_group_sptr;

/// A typedef for weak pointer of @ref homonym_type_group_sptr
typedef weak_ptr<homonym_type_group> homonym_type_group_wptr;

size_t
get_canonical_type_index(const type_base& t);

size_t
get_canonical_type_index(const type_base* t);

size_t
get_canonical_type_index(const type_base_sptr& t);

/// Definition of the private data of @ref type_base.
struct type_base::priv
{
  recursive_mutex		mutex;
  size_t			size_in_bits;
  size_t			alignment_in_bits;
  size_t			canonical_type_index;
  type_base_wptr		canonical_type;
  homonym_type_group_wptr	group;

  // The data member below holds the canonical type that is managed by
  // the smart pointer referenced by the canonical_type data member
  // above.  We are storing this underlying (naked) pointer here, so
  // that users can access it *fast*.  Otherwise, accessing
  // canonical_type above implies creating a shared_ptr, and that has
  // been measured to be slow for some performance hot spots.
  type_base*		naked_canonical_type;

  priv()
    : size_in_bits(),
      alignment_in_bits(),
      canonical_type_index(),
      naked_canonical_type()
  {}

  priv(size_t s,
       size_t a,
       type_base_sptr c = type_base_sptr())
    : size_in_bits(s),
      alignment_in_bits(a),
      canonical_type_index(),
      canonical_type(c),
      naked_canonical_type(c.get())
  {}
}; // end struct type_base::priv

bool
type_is_suitable_for_hash_computing(const type_base&);

// <scope_decl definitions>
struct scope_decl::priv
{
  declarations members_;
  declarations sorted_members_;
  recursive_mutex members_mutex_;
  type_base_sptrs_type member_types_;
  type_base_sptrs_type sorted_member_types_;
  scopes member_scopes_;
  canonical_type_sptr_set_type canonical_types_;
  type_base_sptrs_type sorted_canonical_types_;
  bool clear_sorted_member_types_cache_ = false;
}; // end struct scope_decl::priv

// </scope_decl definitions>

// <environment definitions>

/// The hashing functor for a pair of uint64_t.
struct uint64_t_pair_hash
{
  /// Hashing function for a pair of uint64_t.
  ///
  /// @param p the pair to hash.
  uint64_t
  operator()(const std::pair<uint64_t, uint64_t>& p) const
  {
    return *abigail::hashing::combine_hashes(hash_t(p.first),
					     hash_t(p.second));
  }
};

// <Decl definition>

struct decl_base::priv
{
  // This is mutext is to be used only by add_decl_to_scope.
  recursive_mutex	add_decl_to_scope_mutex_;
  // Local mutex for direct access to local data.
  // This mutex must be taken to access *only* local data.
  recursive_mutex	local_mutex_;
  bool			in_pub_sym_tab_;
  bool			is_anonymous_;
  location		location_;
  std::atomic<context_rel*>	context_;
  interned_string	name_;
  interned_string	qualified_parent_name_;
  // This temporary qualified name is the cache used for the qualified
  // name before the type associated to this decl (if applicable) is
  // canonicalized.  Once the type is canonicalized, the cached use is
  // the data member qualified_parent_name_ above.
  interned_string	temporary_qualified_name_;
  // This is the fully qualified name of the decl.  It contains the
  // name of the decl and the qualified name of its scope.  So if in
  // the parent scopes of the decl, there is one anonymous struct,
  // somewhere in the name, there is going to by an
  // __anonymous_struct__ string, even if the anonymous struct is not
  // the direct containing scope of this decl.
  interned_string	qualified_name_;
  interned_string	temporary_internal_qualified_name_;
  interned_string	internal_qualified_name_;
  interned_string	internal_cached_repr_;
  interned_string	cached_repr_;
  // Unline qualified_name_, scoped_name_ contains the name of the
  // decl and the name of its scope; not the qualified name of the
  // scope.
  interned_string		scoped_name_;
  interned_string		linkage_name_;
  visibility			visibility_;
  decl_base_sptr		declaration_;
  decl_base_wptr		definition_of_declaration_;
  decl_base*			naked_definition_of_declaration_;
  std::atomic<bool>		is_declaration_only_;
  std::list<typedef_decl_sptr>	naming_typedefs_;
  recursive_mutex		naming_typedef_mutex_;

  priv()
    : in_pub_sym_tab_(false),
      is_anonymous_(true),
      context_(nullptr),
      visibility_(VISIBILITY_DEFAULT),
      naked_definition_of_declaration_(),
      is_declaration_only_(false)
  {}

  priv(interned_string name, interned_string linkage_name, visibility vis)
    : in_pub_sym_tab_(false),
      context_(nullptr),
      name_(name),
      qualified_name_(name),
      linkage_name_(linkage_name),
      visibility_(vis),
      naked_definition_of_declaration_(),
      is_declaration_only_(false)
  {
    is_anonymous_ = name_.empty();
  }

  ~priv()
  {
    delete context_.load();
  }
};// end struct decl_base::priv


/// A convenience typedef for a pair of uint64_t which is initially
/// intended to store a pair of pointer values.
typedef std::pair<uint64_t, uint64_t> uint64_t_pair_type;

/// A convenience typedef for a set of @ref uint64_t_pair
typedef unordered_set<uint64_t_pair_type,
		      uint64_t_pair_hash> uint64_t_pairs_set_type;

/// A convenience typedef for a set of pointer to @ref class_or_union
typedef unordered_set<const class_or_union*> class_set_type;

/// A convenience typedef for a set of pointer to @ref function_type.
typedef unordered_set<const function_type*> fn_set_type;

/// A convenience typedef for a map which key is a pair of uint64_t
/// and which value is a boolean.  This is initially intended to cache
/// the result of comparing two (sub-)types.
typedef unordered_map<uint64_t_pair_type, bool,
		      uint64_t_pair_hash> type_comparison_result_type;

/// A set of types sharing the same pretty representation.
///
/// After canonicalization, the types that are in a given homonym type
/// group are sorted into several classes of equivalence.  One class
/// of equivalence is a set of types sharing the same canonical type.
///
/// For a given homonym types group, the classes of equivalence are
/// thus represented by a vector of the different canonical types.
///
/// Read the README-type-canonicalization.txt file for more.
class homonym_type_group
{
  // The pretty representation of the types of the group.
  string			repr_;
  canonical_type_sptr_set_type	types_set_;
  // The types of the group.
  vector<type_base_sptr>	types_;
  // The canonical types of the types in types_.
  list<type_base_sptr>		canonical_types_;
  canonical_type_sptr_set_type	canonical_types_set_;

public:
  homonym_type_group(const string& pretty_representation)
    : repr_(pretty_representation)
  {}

  homonym_type_group(const homonym_type_group&) = delete;

  const string&
  get_name() const
  {return repr_;}

  vector<type_base_sptr>&
  get_types()
  {return types_;}

  const vector<type_base_sptr>&
  get_types() const
  {return types_;}

  const list<type_base_sptr>&
  get_canonical_types() const
  {return canonical_types_;}

  type_base_sptr
  get_canonical_type_for(type_base_sptr t, homonym_type_group_sptr thiz);

  /// @brief Canonicalize a given type that belongs to the current
  /// homonym type group.
  ///
  /// @param t the type to canonicalize.  The type must belong to the
  /// current homonym type group.
  ///
  /// @param this_group a shared pointer to the current @ref
  /// homonym_type_group.  This is useful because the type will point
  /// back to that group.
  ///
  /// @param do_log if true, log canonicalization activity to stderr.
  ///
  /// @param show_stats if true, show timing statistics for each type
  /// canonicalization.
  type_base_sptr
  canonicalize(type_base_sptr t, homonym_type_group_sptr this_group,
	       bool do_log, bool show_stats)
  {
    if (!t)
      return t;

    if (t->get_canonical_type())
      return t->get_canonical_type();

    if (do_log && show_stats)
      std::cerr << "Canonicalization of type '"
		<< t->get_pretty_representation(true, true)
		<< "/@#"
		<< std::hex
		<< t.get()
		<< std::dec
		<< ": ";

    tools_utils::timer tmr;

    if (do_log && show_stats)
      tmr.start();
    type_base_sptr canonical = get_canonical_type_for(t, this_group);

    if (do_log && show_stats)
      tmr.stop();

    if (do_log && show_stats)
      std::cerr << tmr << "\n";

    t->priv_->canonical_type = canonical;
    if (canonical)
      {
	if (!t->priv_->canonical_type_index)
	  t->priv_->canonical_type_index =
	    canonical->priv_->canonical_type_index;
	hash_t h1 = peek_hash_value(*t);
	hash_t h2 = peek_hash_value(*canonical);
	ABG_ASSERT(h1 == h2);
      }
    t->priv_->naked_canonical_type = canonical.get();

    if (class_decl_sptr cl = is_class_type(t))
      if (type_base_sptr d = is_type(cl->get_earlier_declaration()))
	if ((canonical = d->get_canonical_type()))
	  {
	    d->priv_->canonical_type = canonical;
	    d->priv_->naked_canonical_type = canonical.get();
	  }

    if (canonical)
      {
	if (decl_base_sptr d = is_decl_slow(canonical))
	  {
	    auto scope = d->get_scope();
	    // Add the canonical type to the set of canonical types
	    // belonging to its scope.
	    if (scope)
	      {
		if (is_type(scope))
		  // The scope in question is itself a type (e.g, a class
		  // or union).  Let's call that type ST.  We want to add
		  // 'canonical' to the set of canonical types belonging
		  // to ST.
		  if (type_base_sptr c = is_type(scope)->get_canonical_type())
		    // We want to add 'canonical' to the set of
		    // canonical types belonging to the canonical type
		    // of ST.  That way, just looking at the canonical
		    // type of ST is enough to get the types that belong
		    // to the scope of the class of equivalence of ST.
		    scope = is_scope_decl(is_decl(c));
		scope->get_canonical_types().insert(canonical);
		scope->priv_->sorted_canonical_types_.clear();
	      }
	    // else, if the type doesn't have a scope, it's not meant to be
	    // emitted.  This can be the case for the result of the
	    // function strip_typedef, for instance.
	  }
      }
    return canonical;
  }

  void
  clear_types()
  {
    types_set_.clear();
    types_.clear();
  }

  friend void
  add_type(type_base_sptr t, homonym_type_group_sptr group);

  friend void
  add_canonical_type(type_base_sptr t, homonym_type_group_sptr group);
};// end class homonym_type_group

/// A partition of types.
///
/// Each set of the partition is a group of homonym types, i.e, a
/// group of types having the same pretty representation.
///
/// Types in each homonym type group can be canonicalized
/// independantly from the types from other groups.
class type_partition
{
  typedef unordered_map<string,
			homonym_type_group_sptr>
  groups_map_type;

  recursive_mutex mutex;
  vector<homonym_type_group_sptr> groups_;
  groups_map_type groups_map_;

public:

  type_partition(const type_partition&) = delete;

  type_partition() = default;

  void
  add_type_group(homonym_type_group_sptr type_group)
  {
    ABG_ASSERT(type_group);

    string type_repr = type_group->get_name();
    auto it = groups_map_.find(type_repr);

    ABG_ASSERT(it == groups_map_.end());

    lock_guard<recursive_mutex> lock(mutex);
    groups_.push_back(type_group);
    groups_map_[type_repr] = type_group;
  }

  homonym_type_group_sptr
  get_type_group(const string& name)
  {
    lock_guard<recursive_mutex> lock(mutex);
    auto it = groups_map_.find(name);
    if (it != groups_map_.end())
      return it->second;

    return nullptr;
  }

  homonym_type_group_sptr
  get_or_create_type_group(const string& name)
  {
    lock_guard<recursive_mutex> lock(mutex);
    homonym_type_group_sptr group = get_type_group(name);
    if (!group)
      {
	group.reset(new homonym_type_group(name));
	add_type_group(group);
      }

    ABG_ASSERT(group);

    return group;
  }

  homonym_type_group_sptr
  get_or_create_type_group(type_base_sptr t)
  {
    if (!t)
      return nullptr;

    string n =t->get_cached_pretty_representation(/*internal=*/true);
    return get_or_create_type_group(n);
  }

  const vector<homonym_type_group_sptr>&
  get_groups() const
  {return groups_;}

  void
  clear()
  {
    lock_guard<recursive_mutex> lock(mutex);
    groups_.clear();
    groups_map_.clear();
  }

  void
  clear_types()
  {
    lock_guard<recursive_mutex> lock(mutex);
    for (auto& group : groups_)
      group->clear_types();
  }
}; // end class type_partition

/// The private data of the @ref environment type.
struct environment::priv
{
  config				config_;
  type_partition			types_partition_;
  canonical_types_map_type		canonical_types_;
  mutable vector<type_base_sptr>	sorted_canonical_types_;
  type_base_sptr			void_type_;
  mutex				void_type_mutex_;
  type_base_sptr			void_pointer_type_;
  mutex				void_pointer_type_mutex_;
  type_base_sptr			variadic_marker_type_;
  mutex				variadic_marker_type_mutex_;

  // This is a cache for the result of comparing two sub-types (of
  // either class or function types) that are designated by their
  // memory address in the IR.
  thread_local static type_comparison_result_type type_comparison_results_cache_;
  canonical_type_sptr_set_type		extra_live_types_;
  mutex				extra_live_types_mutex_;
  interned_string_pool			string_pool_;

#ifdef WITH_DEBUG_SELF_COMPARISON
  // This is used for debugging purposes.
  // When abidw is used with the option --debug-abidiff, some
  // libabigail internals need to get a hold on the initial binary
  // input of abidw, as well as as the abixml file that represents the
  // ABI of that binary.
  //
  // The intent is the same when doing "abidiff <binary> <binary>".
  // In that case, we don't make any assumption about the nature
  // (ELF/ABIXML) of <binary> other than abidiff expect the two to be
  // equivalent.
  //
  // So this one is the corpus for the input binary.
  corpus_wptr				first_self_comparison_corpus_;
  // This one is the corpus representing the second input binary which
  // is supposed to be equivalent to the first one.
  corpus_wptr				second_self_comparison_corpus_;
  // This is also used for debugging purposes, when using
  //   'abidw --debug-abidiff <binary>'.  It holds the set of mapping of
  // an abixml (canonical) type and its type-id.
  unordered_map<string, uintptr_t>	type_id_canonical_type_map_;
  // Likewise.  It holds a map that associates the pointer to a type
  // read from abixml and the type-id string it corresponds to.
  unordered_map<uintptr_t, string>	pointer_type_id_map_;
#endif
  bool					decl_only_class_equals_definition_;
  bool					use_enum_binary_only_equality_;
  static thread_local bool		allow_type_comparison_results_caching_;
  bool					do_log_;
  optional<bool>			analyze_exported_interfaces_only_;
  optional<bool>			load_all_types_;
  static atomic<size_t>		number_of_threads_to_use_;
#ifdef WITH_DEBUG_SELF_COMPARISON
  bool					self_comparison_debug_on_;
#endif
#ifdef WITH_DEBUG_TYPE_CANONICALIZATION
  // This controls whether to use canonical type comparison during
  // type comparison or not.  This is only used for debugging, when we
  // want to ensure that comparing types using canonical or structural
  // comparison yields the same result.
  bool					use_canonical_type_comparison_;
  // Whether we are debugging type canonicalization or not.  When
  // debugging type canonicalization, a type is compared to its
  // potential canonical type twice: The first time with canonical
  // comparison activated, and the second time with structural
  // comparison activated.  The two comparison should yield the same
  // result, otherwise, canonicalization is "broken" for that
  // particular type.
  bool					debug_type_canonicalization_;
  bool					debug_die_canonicalization_;
#endif

  priv()
    : decl_only_class_equals_definition_(false),
      use_enum_binary_only_equality_(true),
      do_log_(false)
#ifdef WITH_DEBUG_SELF_COMPARISON
    ,
      self_comparison_debug_on_(false)
#endif
#ifdef WITH_DEBUG_TYPE_CANONICALIZATION
    ,
      use_canonical_type_comparison_(true),
      debug_type_canonicalization_(false),
      debug_die_canonicalization_(false)
#endif
  {}

  static size_t
  process_thread_pool_size_string(const string& tps);

  static size_t
  compute_number_of_threads_to_use();

  static void
  allow_type_comparison_results_caching(bool f);

  static bool
  allow_type_comparison_results_caching();

  void
  do_log(bool f)
  {do_log_ = f;}

  bool
  do_log() const
  {return do_log_;}

  /// Cache the result of comparing two sub-types.
  ///
  /// @param first the first sub-type that has been compared. Its
  /// address is going to be stored in the cache.
  ///
  /// @param second the second sub-type that has been compared. Its
  /// address is going to be stored in the cache.
  ///
  /// @param r the result of comparing @p first and @p second.  This
  /// is going to be stored in the cache, as well as the addresses of
  /// @p first and @p second.
  template<typename T>
  void
  cache_type_comparison_result(T& first, T& second, bool r)
  {
    if (allow_type_comparison_results_caching())
      {
	type_comparison_results_cache_.emplace
	  (std::make_pair(reinterpret_cast<uint64_t>(&first),
			  reinterpret_cast<uint64_t>(&second)),
	   r);
      }
  }

  /// Retrieve the result of comparing two sub-types from the cache,
  /// if it was previously stored.
  ///
  /// @param first the first sub-type to consider.
  ///
  /// @param second the second sub-type to consider.  The pair of
  /// addresses of {@p first, @p second} is going to be looked up in
  /// the cache.  If it's present, then the associated result of the
  /// comparison of @p first against @p second is present as well, and
  /// is returned.
  ///
  /// @param r this is an out parameter which is set to the result of
  /// the comparison of @p first against @p second if the pair of
  /// addresses of {@p first, @p second} is present in the cache.
  ///
  /// @return true iff the pair of addresses of {@p first, @p second}
  /// is present in the cache.  In that case, the associated result of
  /// the comparison of @p first against @p second is returned in the
  /// argument of @p r.
  template<typename T>
  bool
  is_type_comparison_cached(T& first, T& second, bool& r)
  {
    if (!allow_type_comparison_results_caching())
      return false;

    type_comparison_result_type::const_iterator it =
      type_comparison_results_cache_.find
      (std::make_pair(reinterpret_cast<uint64_t>(&first),
		      reinterpret_cast<uint64_t>(&second)));
    if (it == type_comparison_results_cache_.end())
      return false;

    r = it->second;
    return true;
  }

  static void
  clear_type_comparison_results_cache();

  /// Populate the canonical types map from the type partition.
  ///
  /// This function iterates over all homonym type groups in the type
  /// partition and, for each group, replaces the corresponding entry
  /// in the canonical types map with the canonical types collected
  /// during the canonicalization of that group.
  ///
  /// This must be called after all types in the partition have been
  /// canonicalized, so that the canonical types map accurately reflects
  /// the result of the canonicalization process.
  void
  populate_canonical_types_map_from_partition()
  {
    for (auto group : types_partition_.get_groups())
      {
	string type_repr = group->get_name();
	auto& canonical_types = canonical_types_[type_repr];
	canonical_types.clear();
	for (auto canonical_type : group->get_canonical_types())
	  canonical_types.push_back(canonical_type);
      }
  }

  /// Get the number of canonical types in the system.
  ///
  /// @return the number of canonical types in the system.
  size_t
  get_number_of_canonical_types()
  {
    size_t n = 0;
    for (auto& entry : canonical_types_)
      for(unsigned i = 0; i < entry.second.size(); ++i)
	++n;

    return n;
  }

#ifdef WITH_DEBUG_SELF_COMPARISON

  const unordered_map<string, uintptr_t>&
  get_type_id_canonical_type_map() const
  {return type_id_canonical_type_map_;}

  unordered_map<string, uintptr_t>&
  get_type_id_canonical_type_map()
  {return type_id_canonical_type_map_;}

  const unordered_map<uintptr_t, string>&
  get_pointer_type_id_map() const
  {return pointer_type_id_map_;}

  unordered_map<uintptr_t, string>&
  get_pointer_type_id_map()
  {return pointer_type_id_map_;}

  string
  get_type_id_from_pointer(uintptr_t ptr) const
  {
    auto it = get_pointer_type_id_map().find(ptr);
    if (it != get_pointer_type_id_map().end())
      return it->second;
    return "";
  }

  string
  get_type_id_from_type(const type_base *t) const
  {return get_type_id_from_pointer(reinterpret_cast<uintptr_t>(t));}

  uintptr_t
  get_canonical_type_from_type_id(const char* type_id) const
  {
    if (!type_id)
      return 0;
    auto it = get_type_id_canonical_type_map().find(type_id);
    if (it != get_type_id_canonical_type_map().end())
      return it->second;
    return 0;
  }

  /// When debugging self comparison, verify that a type T
  /// de-serialized from abixml has the same canonical type as the
  /// initial type built from DWARF that was serialized into T in the
  /// first place.
  ///
  /// @param t deserialized type (from abixml) to consider.
  ///
  /// @param c the canonical type that @p t has, as computed freshly
  /// from the abixml file.
  ///
  /// @return true iff @p c has the same value as the canonical type
  /// that @p t had before being serialized into abixml.
  bool
  check_canonical_type_from_abixml_during_self_comp(const type_base* t,
						    const type_base* c)
  {
    if (!t || !t->get_corpus() || !c)
      return false;

    if (!(t->get_corpus()->get_origin() == ir::corpus::NATIVE_XML_ORIGIN))
      return false;

    // Get the abixml type-id that this type was constructed from.
    string type_id;
    {
      unordered_map<uintptr_t, string>::const_iterator it =
	pointer_type_id_map_.find(reinterpret_cast<uintptr_t>(t));
      if (it == pointer_type_id_map_.end())
	// This type didn't have a type-id in the abixml file.  Maybe
	// it's a function or method type.  So let's just keep going.
	return true;
      type_id = it->second;
    }

    // Get the canonical type the original in-memory type (constructed
    // from DWARF) had when it was serialized into abixml in the first place.
    type_base *original_canonical_type = nullptr;
    if (!type_id.empty())
      {
	unordered_map<string, uintptr_t>::const_iterator it =
	  type_id_canonical_type_map_.find(type_id);
	if (it == type_id_canonical_type_map_.end())
	  return false;
	original_canonical_type = reinterpret_cast<type_base*>(it->second);
      }

    // Now perform the real check.
    //
    // We want to ensure that the canonical type 'c' of 't' is the
    // same as the canonical type of initial in-memory type (built
    // from DWARF) that was serialized into 't' (in abixml) in the
    // first place.
    if (original_canonical_type == c)
      return true;

    return false;
  }

  /// When debugging self comparison, verify that a type T
  /// de-serialized from abixml has the same canonical type as the
  /// initial type built from DWARF that was serialized into T in the
  /// first place.
  ///
  /// @param t deserialized type (from abixml) to consider.
  ///
  /// @return true iff @p c is the canonical type that @p t should
  /// have.
  bool
  check_abixml_canonical_type_propagation_during_self_comp(const type_base* t)
  {
    if (t->get_corpus()
	&& t->get_corpus()->get_origin() == ir::corpus::NATIVE_XML_ORIGIN)
      {
	type_base* c = t->get_naked_canonical_type();
	if (c && !check_canonical_type_from_abixml_during_self_comp(t, c))
	  {
	    string repr = t->get_pretty_representation(true, true);
	    string type_id = get_type_id_from_type(t);
	    std::cerr << "error: canonical type propagation error for '"
		      << repr
		      << "' of type-id: '"
		      << type_id
		      << "' / type: @"
		      << std::hex
		      << t
		      << "/ canon: @"
		      << c
		      << ", should have had canonical type: "
		      << std::hex
		      << get_canonical_type_from_type_id(type_id.c_str())
		      << "\n";
	    return false;
	  }
      }
    return true;
  }

  /// When debugging self comparison, verify that a type T
  /// de-serialized from abixml has the same canonical type as the
  /// initial type built from DWARF that was serialized into T in the
  /// first place.
  ///
  /// @param t deserialized type (from abixml) to consider.
  ///
  /// @param c the canonical type @p t should have.
  ///
  /// @return true iff @p c is the canonical type that @p t should
  /// have.
  bool
  check_canonical_type_from_abixml_during_self_comp(const type_base_sptr& t,
						    const type_base_sptr& c)
  {
    return check_canonical_type_from_abixml_during_self_comp(t.get(), c.get());
  }
#endif
};// end struct environment::priv

bool
compare_using_locations(const decl_base *f,
			const decl_base *s,
			bool& comp_result);

/// A functor to sort decls somewhat topologically.  That is, types
/// are sorted in a way that makes the ones that are defined "first"
/// to come first.
///
/// The topological criteria is a lexicographic sort of the definition
/// location of the type.  For types that have no location (or the
/// same location), it's their qualified name that is used for the
/// lexicographic sort.
struct decl_topo_comp
{
  /// Test if a decl has an artificial or natural location.
  ///
  /// @param d the decl to consider
  ///
  /// @return true iff @p d has a location.
  bool
  has_artificial_or_natural_location(const decl_base* d)
  {return get_artificial_or_natural_location(d).get_value();}

  /// Test if a type has an artificial or natural location.
  ///
  /// @param t the type to consider
  ///
  /// @return true iff @p t has a location.
  bool
  has_artificial_or_natural_location(const type_base* t)
  {
    if (decl_base *d = is_decl(t))
      return has_artificial_or_natural_location(d);
    return false;
  }

  /// The "Less Than" comparison operator of this functor.
  ///
  /// @param f the first decl to be considered for the comparison.
  ///
  /// @param s the second decl to be considered for the comparison.
  ///
  /// @return true iff @p f is less than @p s.
  bool
  operator()(const decl_base *f,
	     const decl_base *s)
  {
    if (!!f != !!s)
      return f && !s;

    if (!f)
      return false;

    // If both decls come from an abixml file, keep the order they
    // have from that abixml file.
    if (has_artificial_or_natural_location(f)
	&& has_artificial_or_natural_location(s)
	&& (((!f->get_corpus() && !s->get_corpus())
	     || (f->get_corpus() && f->get_corpus()->get_origin() == corpus::NATIVE_XML_ORIGIN
		 && s->get_corpus() && s->get_corpus()->get_origin() == corpus::NATIVE_XML_ORIGIN))))
      {
	bool result = false;
	if (compare_using_locations(f, s, result))
	  return result;
      }

    // We reach this point if location data is useless.

    string s1 = f->get_cached_pretty_representation(/*internal=*/false);
    string s2 = s->get_cached_pretty_representation(/*internal=*/false);
    if (s1 != s2)
      return s1 < s2;

    if ((is_function_decl(f) && is_function_decl(s))
	|| (is_var_decl(f) && is_var_decl(f)))
      {
	if (is_function_decl(f) && is_function_decl(s))
	  {
	    s1 = is_function_decl(f)->get_id();
	    s2 = is_function_decl(s)->get_id();
	  }
	else
	  {
	    s1 = is_var_decl(f)->get_id();
	    s2 = is_var_decl(s)->get_id();
	  }

	if (s1 != s2)
	  return s1 < s2;
      }

    if (f->get_translation_unit() && s->get_translation_unit())
      {
	s1 = f->get_translation_unit()->get_absolute_path();
	s2 = s->get_translation_unit()->get_absolute_path();
	if (s1 != s2)
	  return s1 < s2;
      }

    return (s1 < s2);
  }

  /// The "Less Than" comparison operator of this functor.
  ///
  /// @param f the first decl to be considered for the comparison.
  ///
  /// @param s the second decl to be considered for the comparison.
  ///
  /// @return true iff @p f is less than @p s.
  bool
  operator()(const decl_base_sptr f,
	     const decl_base_sptr s)
  {return operator()(f.get(), s.get());}

}; // end struct decl_topo_comp

bool
is_ptr_ref_or_qual_type(const type_base *t);

/// A functor to sort types somewhat topologically.  That is, types
/// are sorted in a way that makes the ones that are defined "first"
/// to come first.
///
/// The topological criteria is a lexicographic sort of the definition
/// location of the type.  For types that have no location, it's their
/// qualified name that is used for the lexicographic sort.
struct type_topo_comp
{
  /// Test if a decl has an artificial or natural location.
  ///
  /// @param d the decl to consider
  ///
  /// @return true iff @p d has a location.
  bool
  has_artificial_or_natural_location(const decl_base* d)
  {return get_artificial_or_natural_location(d).get_value();}

  /// Test if a type has an artificial or natural location.
  ///
  /// @param t the type to consider
  ///
  /// @return true iff @p t has a location.
  bool
  has_artificial_or_natural_location(const type_base* t)
  {
    if (decl_base *d = is_decl(t))
      return has_artificial_or_natural_location(d);
    return false;
  }

  /// The "Less Than" comparison operator of this functor.
  ///
  /// @param f the first type to be considered for the comparison.
  ///
  /// @param s the second type to be considered for the comparison.
  ///
  /// @return true iff @p f is less than @p s.
  bool
  operator()(const type_base_sptr f,
	     const type_base_sptr s)
  {return operator()(f.get(), s.get());}

  bool
  operator()(const type_base_wptr f, const type_base_wptr s)
  {
    type_base_sptr first(f), second(s);
    return operator()(first, second);
  }

  /// The "Less Than" comparison operator of this functor.
  ///
  /// @param f the first type to be considered for the comparison.
  ///
  /// @param s the second type to be considered for the comparison.
  ///
  /// @return true iff @p f is less than @p s.
  bool
  operator()(const type_base *f,
	     const type_base *s)
  {
    if (f == s || !f || !s)
      return false;

    // If both decls come from an abixml file, keep the order they
    // have from that abixml file.
    if (has_artificial_or_natural_location(f)
	&& has_artificial_or_natural_location(s)
	&& ((!f->get_corpus() && !s->get_corpus())
	    || (f->get_corpus()
		&& f->get_corpus()->get_origin() == corpus::NATIVE_XML_ORIGIN
		&& s->get_corpus()
		&& (s->get_corpus()->get_origin()
		    == corpus::NATIVE_XML_ORIGIN))))
      {
	bool result = false;
	if (compare_using_locations(is_decl(f), is_decl(s), result))
	  return result;
      }

    interned_string s1 = f->get_cached_pretty_representation(/*internal=*/false);
    interned_string s2 = s->get_cached_pretty_representation(/*internal=*/false);

    if (s1 != s2)
      return s1 < s2;

    if (is_typedef(f) && is_typedef(s))
      {
	s1 = is_typedef(f)->get_underlying_type()->get_cached_pretty_representation(true);
	s2 = is_typedef(s)->get_underlying_type()->get_cached_pretty_representation(true);

	if (s1 != s2)
	  return s1 < s2;
      }

    type_base *peeled_f = peel_typedef_pointer_or_reference_type(f, /*peel_qual_type=*/true);
    type_base *peeled_s = peel_typedef_pointer_or_reference_type(s, /*peel_qual_type=*/true);

    s1 = peeled_f->get_cached_pretty_representation(true);
    s2 = peeled_s->get_cached_pretty_representation(true);

    if (s1 != s2)
      return s1 < s2;

    if (class_or_union* f_c = is_class_or_union_type(peeled_f))
      if (class_or_union* s_c = is_class_or_union_type(peeled_s))
	{
	  f_c = is_class_or_union_type(look_through_decl_only_class(f_c));
	  s_c = is_class_or_union_type(look_through_decl_only_class(s_c));

	  if (f_c->get_is_anonymous() && s_c->get_is_anonymous())
	    if (f_c->get_naming_typedefs().size()
		!= s_c->get_naming_typedefs().size())
	      return (f_c->get_naming_typedefs().size()
		      > s_c->get_naming_typedefs().size());

	  if (f_c->get_member_types().size()
	      != s_c->get_member_types().size())
	    return (f_c->get_member_types().size()
		    > s_c->get_member_types().size());

	  if (f_c->get_data_members().size()
	      != s_c->get_data_members().size())
	    return (f_c->get_data_members().size()
		    < s_c->get_data_members().size());

	  if (class_decl* f_klass = is_class_type(f_c))
	    if (class_decl* s_klass = is_class_type(s_c))
	      {
		  if (f_klass->get_virtual_mem_fns().size()
		      != s_klass->get_virtual_mem_fns().size())
		    return (f_klass->get_virtual_mem_fns().size()
			    > s_klass->get_virtual_mem_fns().size());

		  if (f_klass->is_struct() != s_klass->is_struct())
		    return !f_klass->is_struct();
	      }
	}

    if (method_type* m_f = is_method_type(peeled_f))
      if (method_type* m_s = is_method_type(peeled_s))
      {
	// If two method types differ from their const-ness, make the
	// const one come first.
	if (m_f->get_is_const() != m_s->get_is_const())
	  return m_f->get_is_const();

	// If two method types have the same name (textual
	// representation), make the non-static one come first.
	bool m_f_static = m_f->get_is_static(),
	  m_s_static = m_s->get_is_static();
	if (m_f_static != m_s_static)
	  return m_f_static < m_s_static;
      }

    // If all pretty representions are equal, sort by
    // hash value and canonical type index.
    hash_t h_f = peek_hash_value(*f);
    hash_t h_s = peek_hash_value(*s);
    if (h_f && h_s && *h_f != *h_s)
      return *h_f < *h_s;

    size_t cti_f = get_canonical_type_index(*f);
    size_t cti_s = get_canonical_type_index(*s);
    if (cti_f != cti_s)
      return cti_f < cti_s;

    if (f->get_native_offset()
	&& s->get_native_offset()
	&& *f->get_native_offset() != *s->get_native_offset())
      return *f->get_native_offset() < *s->get_native_offset();

    decl_base *fd = is_decl(f);
    decl_base *sd = is_decl(s);

    if (!!fd != !!sd)
      return fd && !sd;

    if (!fd
	&& f->get_translation_unit()
	&& s->get_translation_unit())
      {
	string s1 = f->get_translation_unit()->get_absolute_path();
	string s2 = s->get_translation_unit()->get_absolute_path();
	if (s1 != s2)
	  return s1 < s2;
      }

    if (is_function_type(f) && is_function_type(s))
      return false;

    // If the two types have no decls, how come we could not sort them
    // until now? Let's investigate.
    ABG_ASSERT(fd);

    // From this point, fd and sd should be non-nil
    decl_topo_comp decl_comp;
    return decl_comp(fd, sd);
  }
}; //end struct type_topo_comp

/// Functor used to sort types before hashing them.
struct sort_for_hash_functor
{
  /// Return the rank of a given kind of IR node.
  ///
  /// The rank is used to sort a kind of IR node relative to another
  /// one of a different kind.  For instance, a an IR node of
  /// BASIC_TYPE kind has a lower rank than an IR node of ENUM_TYPE
  /// kind.
  ///
  /// @param k the kind of a given IR node.
  ///
  /// @return the rank of the IR node.
  size_t
  rank(enum type_or_decl_base::type_or_decl_kind k)
  {
    size_t result = 0;

    if (k & type_or_decl_base::BASIC_TYPE)
      result = 1;
    if (k & type_or_decl_base::SUBRANGE_TYPE)
      result = 2;
    else if (k & type_or_decl_base::ENUM_TYPE)
      result = 3;
    else if (k & type_or_decl_base::CLASS_TYPE)
      result = 4;
    else if (k & type_or_decl_base::UNION_TYPE)
      result = 5;
    else if (k & type_or_decl_base::FUNCTION_TYPE)
      result = 6;
    else if (k & type_or_decl_base::METHOD_TYPE)
      result = 7;
    else if (k & type_or_decl_base::TYPEDEF_TYPE)
      result = 8;
    else if (k & type_or_decl_base::QUALIFIED_TYPE)
      result = 9;
    else if (k & type_or_decl_base::POINTER_TYPE)
      result = 10;
    else if (k & type_or_decl_base::REFERENCE_TYPE)
      result = 11;
    else if (k & type_or_decl_base::POINTER_TO_MEMBER_TYPE)
      result = 12;
    else if (k & type_or_decl_base::ARRAY_TYPE)
      result = 13;

    return result;
  }

  /// "Less Than" operator for type IR nodes.
  ///
  /// This returns true iff the first operand is less than the second
  /// one.
  ///
  /// IR nodes are first sorted using their rank.  Two IR node of the
  /// same rank are then sorted using their qualified name.
  ///
  /// @param f the first operand to consider.
  ///
  /// @param s the second operand to consider.
  bool
  operator()(const type_base& f, const type_base& s)
  {
    size_t rank_f = rank(f.kind()),
      rank_s = rank(s.kind());

    // If rank_f or rank_s is zero, it probably means there is a new
    // type IR kind that needs proper ranking.
    ABG_ASSERT(rank_f != 0 && rank_s != 0);

    bool result = false;
    if (rank_f < rank_s)
      result = true;
    else if (rank_f == rank_s)
      {
	type_topo_comp comp;
	result = comp(&f,&s);
      }
    return result;
  }

  /// "Less Than" operator for type IR nodes.
  ///
  /// This returns true iff the first operand is less than the second
  /// one.
  ///
  /// IR nodes are first sorted using their rank.  Two IR node of the
  /// same rank are then sorted using their qualified name.
  ///
  /// @param f the first operand to consider.
  ///
  /// @param s the second operand to consider.
  bool
  operator()(const type_base* f, const type_base* s)
  {
    return operator()(*f, *s);
  }

  /// "Less Than" operator for type IR nodes.
  ///
  /// This returns true iff the first operand is less than the second
  /// one.
  ///
  /// IR nodes are first sorted using their rank.  Two IR node of the
  /// same rank are then sorted using their qualified name.
  ///
  /// @param f the first operand to consider.
  ///
  /// @param s the second operand to consider.
  bool
  operator()(const type_base_sptr f, const type_base_sptr s)
  {
    return operator()(f.get(), s.get());
  }

  bool
  operator()(const type_base_wptr f, const type_base_wptr s)
  {
    type_base_sptr first(f), second(s);
    return operator()(first, second);
  }
};//end struct sort_for_hash_functor

type_base_sptr
canonicalize(type_base_sptr type,
	     homonym_type_group_sptr group,
	     bool do_log= false,
	     bool show_stats= false);

type_base_sptr
hash_and_canonicalize_type(type_base_sptr t);

/// Sort types.
///
///
/// Depending on the number of types and on the presence of
/// multithreading support, use C++17 parallel sorting or not.
///
/// @param begin an iterator pointing to the beginning of the sequence
/// of types to sort.
///
/// @param end an iterator pointing to the end of the sequence of
/// types to sort.
///
/// @param comp the comparison functor to use for sorting.
///
/// @param do_log emit leg messges if set to true.
///
/// @tparm IteratorType the iterator type to use for @p begin @p end.
///
/// @tparm SortingFunctorType the sorting functor to use.
template <typename IteratorType, typename SortingFunctorType>
void
sort_types(IteratorType begin,
	   IteratorType end,
	   SortingFunctorType comp,
	   bool do_log = false)
{
  auto d = std::distance(begin, end);
  if (do_log)
    std::cerr << "number of types to canonicalize: " << d << std::endl;
#if HAS_PARALLEL_SORT_SUPPORT
  if (d > 1200000)
    {
      if (do_log)
	std::cerr << "using sort(std::execution::par, ...)\n";
      std::sort(std::execution::par, begin, end, comp);
    }
  else
    {
      if (do_log)
	std::cerr << "using sort(std::execution::seq, ...)\n";
      std::sort(std::execution::seq, begin, end, comp);
    }
#else
  if (do_log)
    std::cerr << "using sort(begin, end, comp)\n";
  std::sort(begin, end, comp);
#endif
}

/// Sort types before hashing (and then canonicalizing) them.
///
/// @param begin an iterator pointing to the beginning of the sequence
/// of types to sort.
///
/// @param end an iterator pointing to the end of the sequence of
/// types to sort.
///
/// @param do_log emit leg messges if set to true.
///
/// @tparm IteratorType the iterator type to use for @p begin @p end.
template <typename IteratorType>
void
sort_types_for_hash_computing_and_c14n(IteratorType begin,
				       IteratorType end,
				       bool do_log = false)
{
  sort_for_hash_functor comp;
  return sort_types(begin, end, comp, do_log);
}

void
sort_types_for_hash_computing_and_c14n(vector<type_base_sptr>& types);

void
move_member_type_to_canonicalized_scope(decl_base_sptr member_type);

/// Move a sequence of types from their current scope to the scope of
/// their canonical type.
///
/// @param member_types the sequence of member types to move.
///
/// @tparm SequenceType the type of the sequence of @p member_types.
template<typename SequenceType>
void
move_member_types_to_canonicalized_scope(const SequenceType& member_types)
{
  for (auto member_type : member_types)
    if (is_member_type(member_type))
      if (decl_base_sptr decl_of_type = get_type_declaration(member_type))
	move_member_type_to_canonicalized_scope(decl_of_type);
}

/// Partition a sequence of types into homonym type groups.
///
/// Each type in the sequence is added to the homonym type group that
/// corresponds to its pretty representation.  If no such group exists,
/// it is created and added to the partition held by @p env.
///
/// @tparam SequenceType the type of the sequence of types to partition.
/// It must be an iterable sequence of @ref type_base_sptr.
///
/// @param types the sequence of types to partition.
template<typename SequenceType>
void
partition_types(SequenceType types)
{
  if (types.empty())
    return;

  auto first = types.front();
  environment& env = const_cast<environment&>(first->get_environment());

  homonym_type_group_sptr group;
  interned_string type_repr;

  env.priv_->types_partition_.clear_types();

  for (auto type : types)
    {
      type_repr =
	type->get_cached_pretty_representation(/*internal=*/true);
      group = env.priv_->types_partition_.get_or_create_type_group(type_repr);
      ABG_ASSERT(group);
      add_type(type, group);
    }
}

/// A task that adjusts canonicalized types after c14n has already
/// happened, in its own thread.
struct adjust_canonicalized_types_task : public abigail::workers::task
{
  type_base_sptr type;

  adjust_canonicalized_types_task(type_base_sptr t)
    : type(t)
  {}

  virtual void
  perform()
  {
    type_base_sptr canonical_type = type->get_canonical_type();
    ABG_ASSERT(canonical_type);
    maybe_adjust_canonical_type(canonical_type, type);
  }
}; //end struct adjust_canonicalized_types_task

/// Convenience typedef for a shared pointer to @ref
/// adjust_canonicalized_types_task.
typedef shared_ptr<adjust_canonicalized_types_task>
adjust_canonicalized_types_task_sptr;

/// Adjust types after they have been canonicalized.
///
/// @tparam SequenceType the type of the sequences of types to
/// consider.
///
/// @param types the types to adjust.  These must be canonicalized.
///
/// @param do_log log the progress if true.
template<typename SequenceType>
void
adjust_canonicalized_types(SequenceType types, bool do_log)
{
  size_t num_workers =
    std::min(environment::get_number_of_threads_to_use(), types.size());
  queue task_queue(num_workers);

  if (do_log)
    std::cerr << "Using " << num_workers << " threads to adjust canonical types ...\n";

  type_base_sptr type, canonical_type;
  for (auto& type : types)
    {
      adjust_canonicalized_types_task_sptr tsk
	(new adjust_canonicalized_types_task(type));
      ABG_ASSERT(task_queue.schedule_task(tsk));
    }

  // Wait for all worker threads to finish their job and wind down.
  task_queue.wait_for_workers_to_complete();
}

/// A task that canonicalizes one homonym type group in its own
/// thread.
struct c14n_task : public abigail::workers::task
{
  homonym_type_group_sptr group;
  bool is_ok = true;
  bool do_log = false;
  bool do_show_stats = false;
  string error_message;
  string log_message;

  c14n_task(homonym_type_group_sptr g,
	    bool log = false, bool show_stats = false)
    : group(g),
      do_log(log),
      do_show_stats(show_stats)
  {}

  virtual void
  perform()
  {
    tools_utils::timer tmr;
    ostringstream o;

    if (do_log)
      {
	o << "canonicalizing group: '" << group->get_name() << "'...\n";
	tmr.start();
      }

    environment::priv::allow_type_comparison_results_caching(true);

    for (auto type : group->get_types())
      canonicalize(type, group, do_log, do_show_stats);

    environment::priv::clear_type_comparison_results_cache();

    environment::priv::allow_type_comparison_results_caching(false);

    if (do_log)
      {
	tmr.stop();
	o << "canonicalizing of group: '" << group->get_name()
	  << "' DONE in"
	  << tmr
	  << "\n";
	log_message = o.str();
      }
  }
}; // end struct c14n_task;

/// A convenience typedef for a shared pointer to @ref c14n_task
typedef shared_ptr<c14n_task> c14n_task_sptr;

void
canonicalize_homonym_type_groups(const vector<homonym_type_group_sptr>& groups,
				 bool do_log, bool show_stats);

/// Compute the canonical type for all the IR types of the system.
///
/// After invoking this function, the time it takes to compare two
/// types of the IR is equivalent to the time it takes to compare
/// their pointer value.  That is faster than performing a structural
/// (A.K.A. member-wise) comparison.
///
/// @tparam SequenceType the type of the input sequence of types to
/// canonicalize.
///
/// @param types the input sequence of types to canonicalize.
///
/// @param do_log if true, then log the progress of what the function is
/// doing.
///
/// @param show_stat if true, then log minutiae info about internal
/// stuff like type caonicalization details.
template<typename SequenceType>
void
canonicalize_types(const SequenceType&	types,
		   bool		do_log = false,
		   bool		show_stats = false)
{
  if (types.empty())
    return;

  auto first = types.front();
  environment& env = const_cast<environment&>(first->get_environment());

  tools_utils::timer tmr, global_tmr;

  bool saved_decl_only_class_equals_definition =
    env.decl_only_class_equals_definition();

  // Compare types by considering that decl-only classes don't
  // equal their definition.
  env.decl_only_class_equals_definition(false);

  if (do_log)
    {
      std::cerr << "Partitioning " << types.size() << " types ...\n";
      tmr.start();
      global_tmr.start();
    }

  partition_types(types);

  if (do_log)
    {
      tmr.stop();
      std::cerr << "Partitioning of types DONE in: " << tmr << "\n\n";
    }

    if (do_log)
      std::cerr << "Canonicalizing " << types.size() << " types ...\n";

  canonicalize_homonym_type_groups(env.priv_->types_partition_.get_groups(),
				   do_log, show_stats);

  if (do_log)
    {
      std::cerr << "Populating canonical type map from partition ..." << "\n";
      tmr.start();
    }

  adjust_canonicalized_types(types, do_log);

  // This part however is done sequentially.
  env.priv_->populate_canonical_types_map_from_partition();

  if (do_log)
    {
      tmr.stop();
      std::cerr << "Populating canonical type map "
		<< "from partition DONE in " << tmr << "\n\n";
    }

  env.decl_only_class_equals_definition
    (saved_decl_only_class_equals_definition);

  if (do_log)
    {
      global_tmr.stop();
      std::cerr
	<< "Finished types canonicalizing & adjusting in: "
	<< global_tmr
	<< "\n";
    }
}

/// Hash and canonicalize a sequence of types.
///
/// Note that this function first sorts the types, then hashes them
/// and then canonicalizes them.
///
/// Operations must be done in that order to get predictable results.
///
/// @tparm SequenceType the type of the sequence of types to hash &
/// canonicalize.
///
/// @param types the sequence of types to to hash and canonicalize.
///
/// @param do_log if true, then this functions emits logs about its
/// progression.
template <typename SequenceType>
void
hash_and_canonicalize_types(SequenceType	&types,
			    bool		do_log = false,
			    bool		show_stats = false)
{
  tools_utils::timer tmr;

  if (do_log)
    {
      std::cerr << "Preparing types before sorting  ... \n";
      tmr.start();
    }

  for (auto type : types)
    if (type)
      {
	type_or_decl_base_sptr artifact = type;
	artifact->priv_->get_ready_for_canonicalization();
      }


  if (do_log)
    {
      tmr.stop();
      std::cerr << "Preparing types before sorting DONE in " << tmr << " \n";
    }

  if (do_log)
    {
      std::cerr << "sorting types before hashing ... \n";
      tmr.start();
    }

  sort_types_for_hash_computing_and_c14n(types.begin(), types.end(), do_log);

  if (do_log)
    {
      tmr.stop();
      std::cerr << "sorted types for hashing in: " << tmr << "\n\n";

      std::cerr << "hashing types before c14n ...\n";
      tmr.start();
    }

  for (auto type : types)
    if (!peek_hash_value(*type))
      type->hash_value();

  if (do_log)
    {
      tmr.stop();
      std::cerr << "hashed types in: " << tmr << "\n\n";
    }

  canonicalize_types(types, do_log, show_stats);
}

/// Sort and canonicalize a sequence of types.
///
/// Note that this function does NOT hash the types.  It thus assumes
/// that the types are allready hashed.
///
/// Operations must be done in that order (sorting and then
/// canonicalizing) to get predictable results.
///
/// @param begin an iterator pointing to the first element of the
/// sequence of types to hash and canonicalize.
///
/// @param begin an iterator pointing past-the-end of the sequence of
/// types to hash and canonicalize.
///
/// @param deref this is a lambda that is used to dereference the
/// types contained in the sequence referenced by iterators @p begin
/// and @p end.
template <typename IteratorType,
	  typename deref_lambda>
void
sort_and_canonicalize_types(IteratorType	begin,
			    IteratorType	end,
			    deref_lambda	deref)
{
  sort_types_for_hash_computing_and_c14n(begin, end);
  canonicalize_types(begin, end, deref);
}

/// Lookup a type (with a given name) in a map that associates a type
/// name to a type.  If there are several types with a given name,
/// then try to return the first one that is not decl-only.
/// Otherwise, return the last of such types, that is, the last one
/// that got registered.
///
/// @tparam TypeKind the type of the type this function is supposed to
/// return.
///
/// @param type_name the name of the type to lookup.
///
/// @param type_map the map in which to look.
///
/// @return a shared_ptr to the type found.  If no type was found or
/// if the type found was not of type @p TypeKind then the function
/// returns nil.
template <class TypeKind>
static shared_ptr<TypeKind>
lookup_type_in_map(const interned_string& type_name,
		   const istring_type_base_wptrs_map_type& type_map)
{
  istring_type_base_wptrs_map_type::const_iterator i = type_map.find(type_name);
  if (i != type_map.end())
    {
      // Walk the types that have the name "type_name" and return the
      // first one that is not declaration-only ...
      for (auto j : i->second)
	{
	  type_base_sptr t(j);
	  decl_base_sptr d = is_decl(t);
	  if (d && !d->get_is_declaration_only())
	    return std::dynamic_pointer_cast<TypeKind>(type_base_sptr(j));
	}
      // ... or return the last type with the name "type_name" that
      // was recorded.  It's likely to be declaration-only if we
      // reached this point.
      return dynamic_pointer_cast<TypeKind>(type_base_sptr(i->second.back()));
    }
  return shared_ptr<TypeKind>();
}

template <typename TypeArtifact, typename TUOrCorpus>
shared_ptr<TypeArtifact>
lookup_type(const shared_ptr<TypeArtifact>& t, const TUOrCorpus& toc)
{
  shared_ptr<TypeArtifact> result;
  interned_string type_name = get_type_name(t);
  {
    lock_guard<mutex> lock(toc.priv_->types_mutex_);
    if (const auto& m = toc.priv_->get_types().get_type_map(typeid(*t)))
      result = lookup_type_in_map<TypeArtifact>(type_name, *m);
  }
  return result;
}

template <typename TypeArtifact, typename TUOrCorpus>
shared_ptr<TypeArtifact>
lookup_type(const TypeArtifact& t, const TUOrCorpus& toc)
{
  shared_ptr<TypeArtifact> result;
  interned_string type_name = get_type_name(t);
  {
    lock_guard<recursive_mutex> lock(toc.priv_->types_mutex_);
    if (const auto& m = toc.priv_->get_types().get_type_map(typeid(t)))
      result = lookup_type_in_map<TypeArtifact>(type_name, *m);
  }
  return result;
}

template <typename TypeArtifact, typename TUOrCorpus>
shared_ptr<TypeArtifact>
lookup_type(const interned_string& type_name, const TUOrCorpus& toc)
{
  shared_ptr<TypeArtifact> result;
  {
    std::lock_guard<std::recursive_mutex> lock(toc.priv_->types_mutex_);
    if (auto m = toc.priv_->get_types().get_type_map(typeid(TypeArtifact)))
      result = lookup_type_in_map<TypeArtifact>(type_name, *m);
  }
  return result;
}

template <typename TypeArtifact, typename TUOrCorpus>
shared_ptr<TypeArtifact>
lookup_type(const string& n, const TUOrCorpus& toc)
{
  shared_ptr<TypeArtifact> result;
  interned_string type_name = toc.get_environment().intern(n);
  {
    std::lock_guard<recursive_mutex> lock(toc.priv_->types_mutex_);
    if (auto m = toc.priv_->get_types().get_type_map(typeid(TypeArtifact)))
      result = lookup_type_in_map<TypeArtifact>(type_name, *m);
  }
  return result;
}

// <class_or_union::priv definitions>
struct class_or_union::priv
{
  typedef_decl_wptr			naming_typedef_;
  recursive_mutex			naming_typedef_mutex_;
  data_members				data_members_;
  data_members				static_data_members_;
  data_members				non_static_data_members_;
  recursive_mutex			data_members_mutex_;
  member_functions			member_functions_;
  recursive_mutex			member_functions_mutex_;
  bool					member_functions_sorted_;
  // A map that associates a linkage name to a member function.
  string_mem_fn_sptr_map_type		mem_fns_map_;
  // A map that associates function signature strings to member
  // function.
  string_mem_fn_ptr_map_type		signature_2_mem_fn_map_;
  member_function_templates		member_function_templates_;
  member_class_templates		member_class_templates_;
  // The set of classes which layouts are currently being compared
  // against this one.  This is to avoid endless loops.
  unordered_set<type_base*>		comparing_class_layouts_;
  // The set of pairs of class types being currently compared.  It's
  // used to avoid endless loops while recursively comparing types.
  // This should be empty when none of the 'equal' overloads are
  // currently being invoked.  These are stored in thread local
  // storage to allow for concurrent class comparisons.
  thread_local static class_set_type	left_classes_being_compared_;
  thread_local static class_set_type	right_classes_being_compared_;
  // The set of classes which flat representation is currently being
  // printed by get_class_or_union_flat_representation, in a given
  // thread.  This is to avoid endless looping while emitting the flat
  // representation.  This is stored in thread local storage to allow
  // for concurrent printing of flat representation of classes or
  // unions.
  thread_local static class_set_type	classes_being_printed_;

  priv()
  {}

  priv(class_or_union::data_members& data_mbrs,
       class_or_union::member_functions& mbr_fns)
    : data_members_(data_mbrs),
      member_functions_(mbr_fns),
      member_functions_sorted_(false)
  {
    for (const auto& data_member: data_members_)
      if (get_member_is_static(data_member))
	static_data_members_.push_back(data_member);
      else
	non_static_data_members_.push_back(data_member);
  }

  /// Mark a pair of classes or unions as being currently compared
  /// using the class_or_union== operator.
  ///
  /// Note that this marking business is to avoid infinite loop when
  /// comparing a pair of classes or unions. If via the comparison of
  /// a data member or a member function a recursive re-comparison of
  /// the class or union is attempted, the marking process helps to
  /// detect that infinite loop possibility and avoid it.
  ///
  /// @param first the class or union (of the pair) to mark as being
  /// currently compared.
  ///
  /// @param second the second class or union (of the pair) to mark as
  /// being currently compared.
  void
  mark_as_being_compared(const class_or_union& first,
			 const class_or_union& second) const
  {
    left_classes_being_compared_.insert(&first);
    right_classes_being_compared_.insert(&second);
  }

  /// Mark a pair of classes or unions as being currently compared
  /// using the class_or_union== operator.
  ///
  /// Note that this marking business is to avoid infinite loop when
  /// comparing a pair of classes or unions. If via the comparison of
  /// a data member or a member function a recursive re-comparison of
  /// the class or union is attempted, the marking process helps to
  /// detect that infinite loop possibility and avoid it.
  ///
  /// @param first the class or union (of the pair) to mark as being
  /// currently compared.
  ///
  /// @param second the second class or union (of the pair) to mark as
  /// being currently compared.
  void
  mark_as_being_compared(const class_or_union* first,
			 const class_or_union* second) const
  {mark_as_being_compared(*first, *second);}

  /// Mark a pair of classes or unions as being currently compared
  /// using the class_or_union== operator.
  ///
  /// Note that this marking business is to avoid infinite loop when
  /// comparing a pair of classes or unions. If via the comparison of
  /// a data member or a member function a recursive re-comparison of
  /// the class or union is attempted, the marking process helps to
  /// detect that infinite loop possibility and avoid it.
  ///
  /// @param first the class or union (of the pair) to mark as being
  /// currently compared.
  ///
  /// @param second the second class or union (of the pair) to mark as
  /// being currently compared.
  void
  mark_as_being_compared(const class_or_union_sptr& first,
			 const class_or_union_sptr& second) const
  {mark_as_being_compared(*first, *second);}

  /// If a pair of class_or_union has been previously marked as
  /// being compared -- via an invocation of mark_as_being_compared()
  /// this method unmarks it.  Otherwise is has no effect.
  ///
  /// This method is not thread safe because it uses the static data
  /// member classes_being_compared_.  If you wish to use it in a
  /// multi-threaded environment you should probably protect the
  /// access to that static data member with a mutex or somesuch.
  ///
  /// @param first the first instance of class_or_union (of the pair)
  /// to unmark.
  ///
  /// @param second the second instance of class_or_union (of the
  /// pair) to unmark.
  void
  unmark_as_being_compared(const class_or_union& first,
			   const class_or_union& second) const
  {
    left_classes_being_compared_.erase(&first);
    right_classes_being_compared_.erase(&second);
  }

  /// If a pair of class_or_union has been previously marked as
  /// being compared -- via an invocation of mark_as_being_compared()
  /// this method unmarks it.  Otherwise is has no effect.
  ///
  /// This method is not thread safe because it uses the static data
  /// member classes_being_compared_.  If you wish to use it in a
  /// multi-threaded environment you should probably protect the
  /// access to that static data member with a mutex or somesuch.
  ///
  /// @param first the first instance of class_or_union (of the pair)
  /// to unmark.
  ///
  /// @param second the second instance of class_or_union (of the
  /// pair) to unmark.
  void
  unmark_as_being_compared(const class_or_union* first,
			   const class_or_union* second) const
  {
    if (!first || !second)
      return;
    unmark_as_being_compared(*first, *second);
  }

  /// Test if a pair of class_or_union is being currently compared.
  ///
  ///@param first the first class or union (of the pair) to test for.
  ///
  ///@param second the second class or union (of the pair) to test for.
  ///
  /// @return true if the pair {@p first, @p second} is being
  /// compared, false otherwise.
  bool
  comparison_started(const class_or_union& first,
		     const class_or_union& second) const
  {
    return (left_classes_being_compared_.count(&first)
	    || right_classes_being_compared_.count(&second)
	    || left_classes_being_compared_.count(&second)
	    || right_classes_being_compared_.count(&first));
  }

  /// Test if a pair of class_or_union is being currently compared.
  ///
  ///@param first the first class or union (of the pair) to test for.
  ///
  ///@param second the second class or union (of the pair) to test for.
  ///
  /// @return true if the pair {@p first, @p second} is being
  /// compared, false otherwise.
  bool
  comparison_started(const class_or_union* first,
		     const class_or_union* second) const
  {
    if (first && second)
      return comparison_started(*first, *second);
    return false;
  }

  /// Mark a given instance of @ref class_or_union as being
  /// flat-representation-printed.
  ///
  /// This is to avoid endless looping in, e.g,
  /// get_class_or_union_flat_representation.
  ///
  /// @param cou the instance of @ref class_or_union to consider.
  static void
  set_printing_flat_representation(const class_or_union* cou)
  {classes_being_printed_.insert(cou);}

  /// Un-mark a given instance of @ref class_or_union as being
  /// flat-representation-printed.
  ///
  /// This is to avoid endless looping in, e.g,
  /// get_class_or_union_flat_representation.
  ///
  /// @param cou the instance of @ref class_or_union to consider.
  static void
  unset_printing_flat_representation(const class_or_union* cou)
  {
    classes_being_printed_.erase(cou);
  }

  /// Test if a given instance of @ref class_or_union is being
  /// flat-representation-printed.
  ///
  /// This is to avoid endless looping in e.g,
  /// get_class_or_union_flat_representation.
  ///
  /// @param cou the instance of @ref class_or_union to consider.
  ///
  /// @return true iff @p cou is being flat-representation-printed.
  static bool
  is_printing_flat_representation(const class_or_union* cou)
  {
    if (classes_being_printed_.find(cou) != classes_being_printed_.end())
      return true;
    return false;
  }
}; // end struct class_or_union::priv

/// The private data for the class_decl type.
struct class_decl::priv
{
  base_specs					bases_;
  unordered_map<string, base_spec_sptr>	bases_map_;
  member_functions				virtual_mem_fns_;
  virtual_mem_fn_map_type			virtual_mem_fns_map_;
  recursive_mutex				virtual_mem_fns_mutex_;
  atomic<bool>					is_struct_;

  priv()
    : is_struct_(false)
  {}

  priv(bool is_struct, class_decl::base_specs& bases)
    : bases_(bases),
      is_struct_(is_struct)
  {
  }

  priv(bool is_struct)
    : is_struct_(is_struct)
  {}
};// end struct class_decl::priv

// <function_type::priv definitions>

/// The type of the private data of the @ref function_type type.
struct function_type::priv
{
  parameters parms_;
  type_base_wptr return_type_;
  interned_string cached_name_;
  interned_string temp_cached_name_;
  interned_string internal_cached_name_;
  interned_string temp_internal_cached_name_;
  // The set of pairs of function types being currently compared.  It's used
  // to avoid endless loops while recursively comparing types.  This
  // should be empty when none of the 'equal' overloads are currently
  // being invoked.  These are stored in thread local storage to allow
  // for concurrent class comparisons.
  thread_local static fn_set_type	left_fn_types_being_compared_;
  thread_local static fn_set_type	right_fn_types_being_compared_;
  // The set of function types which pretty representation is
  // currently being printed by // in a given thread.  This is to
  // avoid endless looping while emitting the pretty representation.
  // This is stored in thread local storage to allow for concurrent
  // printing of pretty representations of function types.
  thread_local static fn_set_type	fn_types_being_printed_;

  priv()
  {}

  priv(const parameters&	parms,
       type_base_sptr		return_type)
    : parms_(parms),
      return_type_(return_type)
  {}

  priv(type_base_sptr return_type)
    : return_type_(return_type)
  {}

  /// Mark a given pair of @ref function_type as being compared.
  ///
  /// @param first the first @ref function_type of the pair being
  /// compared, to mark.
  ///
  /// @param second the second @ref function_type of the pair being
  /// compared, to mark.
  void
  mark_as_being_compared(const function_type& first,
			 const function_type& second) const
  {
    left_fn_types_being_compared_.insert(&first);
    right_fn_types_being_compared_.insert(&second);
  }

  /// Mark a given pair of @ref function_type as being compared.
  ///
  /// @param first the first @ref function_type of the pair being
  /// compared, to mark.
  ///
  /// @param second the second @ref function_type of the pair being
  /// compared, to mark.
  void
  unmark_as_being_compared(const function_type& first,
			   const function_type& second) const
  {
    left_fn_types_being_compared_.erase(&first);
    right_fn_types_being_compared_.erase(&second);
  }

  /// Tests if a @ref function_type is currently being compared.
  ///
  /// @param type the function type to take into account.
  ///
  /// @return true if @p type is being compared.
  bool
  comparison_started(const function_type& first,
		     const function_type& second) const
  {
    return (left_fn_types_being_compared_.count(&first)
	    ||
	    right_fn_types_being_compared_.count(&second));
  }

  /// Mark a given function pointer as being pretty-printed by
  /// add_outer_pointer_to_fn_type_expr.
  ///
  /// This is useful to detect cycles in the type graph and avoid endless
  /// loops while pretty-printing a function type.
  ///
  /// @param fn_type the function type to consider.
  static void
  set_is_pretty_printing(function_type* fn_type)
  {fn_types_being_printed_.insert(fn_type);}

  /// Unmark a given function pointer as being pretty-printed by
  /// add_outer_pointer_to_fn_type_expr.
  ///
  /// This is useful to detect cycles in the type graph and avoid endless
  /// loops while pretty-printing a function type.
  ///
  /// @param fn_type the function type to consider.
  static void
  unset_is_pretty_printing(function_type* fn_type)
  {fn_types_being_printed_.erase(fn_type);}

  /// Getter of the 'is_pretty_printing_' boolean.
  ///
  /// That boolean marks the fact that the current @ref function_type
  /// (and its sub-types graph) is being walked for the purpose of
  /// printing its flat representation.  This is useful to detect
  /// cycles in the graph and avoid endless loops.

  /// Test if a given function pointer is being pretty-printed by
  /// add_outer_pointer_to_fn_type_expr.
  ///
  /// This is useful to detect cycles in the type graph and avoid
  /// endless loops while pretty-printing a function type.
  ///
  /// @param fn_type the function type to consider.
  ///
  /// @return true iff @p fn_type is being pretty-printed.
  static bool
  is_pretty_printing(function_type* fn_type)
  {
    if (fn_types_being_printed_.find(fn_type) != fn_types_being_printed_.end())
      return true;
    return false;
  }
};// end struc function_type::priv

// </function_type::priv definitions>

size_t
get_canonical_type_index(const type_base& t);

bool
type_originates_from_corpus(type_base_sptr t, corpus_sptr& c);

void
maybe_update_types_lookup_map(const decl_base_sptr decl);

void
bind_function_type_life_time(const function_type_sptr& fn_type,
			     translation_unit_sptr tu);

} // end namespace ir

} // end namespace abigail

#endif // __ABG_IR_PRIV_H__
