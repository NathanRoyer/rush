use core::marker::PhantomData;
use alloc::string::String;
use alloc::vec::Vec;
use core::fmt;
use super::*;

const MAX_COLLECTED_VEC_CAP: usize = 16;

pub type RefCount = Arc<()>;
pub struct RefIndex<T>(usize, PhantomData<T>);

/// Index to a string in a [`Stores`]
pub type StrIndex = RefIndex<RushStr>;
/// Index to a vector in a [`Stores`]
pub type VecIndex = RefIndex<ValueVec>;
/// Index to a map in a [`Stores`]
pub type MapIndex = RefIndex<ValueMap>;

#[derive(Debug)]
pub struct RushStr {
    inner: String,
    ref_count: RefCount,
}

#[derive(Debug)]
pub struct ValueVec {
    inner: Vec<Value>,
    ref_count: RefCount,
}

/// Internal map object
#[derive(Debug)]
pub struct ValueMap {
    pub keys: Vec<Value>,
    pub values: Vec<Value>,
    ref_count: RefCount,
}

trait GetRefCount {
    fn ref_count(&self) -> &RefCount;
}

impl GetRefCount for RushStr {
    fn ref_count(&self) -> &RefCount {
        &self.ref_count
    }
}

impl GetRefCount for ValueVec {
    fn ref_count(&self) -> &RefCount {
        &self.ref_count
    }
}

impl GetRefCount for ValueMap {
    fn ref_count(&self) -> &RefCount {
        &self.ref_count
    }
}

fn collect_slot<T: GetRefCount, F: Fn(RefIndex<T>, RefCount) -> BuiltIn>(slot: &Option<T>, i: usize, new: F) -> Option<Value> {
    let item = slot.as_ref()?;
    let ref_count = item.ref_count();

    match Arc::strong_count(ref_count) {
        1 => Some(new(RefIndex(i, PhantomData), ref_count.clone()).into()),
        _ => None,
    }
}

struct Store<T: GetRefCount> {
    slots: Vec<Option<T>>,
}

impl<T: GetRefCount> Default for Store<T> {
    fn default() -> Self {
        Self { slots: Vec::new() }
    }
}

impl<T: GetRefCount> Store<T> {
    fn get(&self, index: RefIndex<T>) -> Option<&T> {
        self.slots.get(index.0)?.as_ref()
    }

    fn get_mut(&mut self, index: RefIndex<T>) -> Option<&mut T> {
        self.slots.get_mut(index.0)?.as_mut()
    }

    fn place(&mut self, value: T) -> RefIndex<T> {
        let mut iter = self.slots.iter();
        let mut i = self.slots.len();

        match iter.position(Option::is_none) {
            Some(pos) => i = pos,
            None => self.slots.push(None),
        }

        self.slots[i] = Some(value);
        RefIndex(i, PhantomData)
    }
}

/// Collection of reference-counted items
#[derive(Default)]
pub struct Stores {
    str_store: Store<RushStr>,
    vec_store: Store<ValueVec>,
    map_store: Store<ValueMap>,
    vectors: Vec<Vec<Value>>,
    strings: Vec<String>,
}

impl Stores {
    pub fn get_str(&self, i: StrIndex) -> Option<&str> {
        let string = self.str_store.get(i)?;
        Some(string.inner.as_str())
    }

    pub fn get_vec(&self, i: VecIndex) -> Option<&[Value]> {
        let vec = self.vec_store.get(i)?;
        Some(vec.inner.as_slice())
    }

    pub fn get_map(&self, i: MapIndex) -> Option<&ValueMap> {
        self.map_store.get(i)
    }

    pub fn get_str_mut(&mut self, i: StrIndex) -> Option<&mut String> {
        let string = self.str_store.get_mut(i)?;
        Some(&mut string.inner)
    }

    pub fn get_vec_mut(&mut self, i: VecIndex) -> Option<&mut Vec<Value>> {
        let vec = self.vec_store.get_mut(i)?;
        Some(&mut vec.inner)
    }

    pub fn get_map_mut(&mut self, i: MapIndex) -> Option<&mut ValueMap> {
        self.map_store.get_mut(i)
    }

    pub fn new_string(&mut self, inner: String) -> Value {
        let ref_count = RefCount::new(());

        let string = RushStr {
            inner,
            ref_count: ref_count.clone(),
        };

        let i = self.str_store.place(string);
        Value::from(BuiltIn::Str(i, ref_count))
    }

    pub fn new_vec(&mut self, inner: Vec<Value>) -> Value {
        let ref_count = RefCount::new(());

        let vec = ValueVec {
            inner,
            ref_count: ref_count.clone(),
        };

        let i = self.vec_store.place(vec);
        Value::from(BuiltIn::Vec(i, ref_count))
    }

    pub fn new_map(&mut self, keys: Vec<Value>, values: Vec<Value>) -> Value {
        let ref_count = RefCount::new(());

        let map = ValueMap {
            keys,
            values,
            ref_count: ref_count.clone(),
        };

        let i = self.map_store.place(map);
        Value::from(BuiltIn::Map(i, ref_count))
    }

    pub fn string(&mut self) -> String {
        self.strings.pop().unwrap_or_default()
    }

    pub fn collect_string(&mut self, mut string: String) {
        string.clear();

        if string.capacity() < MAX_COLLECTED_VEC_CAP {
            self.strings.push(string);
        }
    }

    pub fn value_vec<I: IntoIterator<Item = Value>>(&mut self, src: I) -> Vec<Value> {
        let mut vec = self.vectors.pop().unwrap_or_default();
        vec.extend(src);
        vec
    }

    pub fn collect_value_vec(&mut self, mut vec: Vec<Value>) {
        for value in vec.drain(..) {
            self.collect(value);
        }

        if vec.capacity() < MAX_COLLECTED_VEC_CAP {
            self.vectors.push(vec);
        }
    }

    pub fn unpack<const N: usize>(&mut self, mut vec: Vec<Value>) -> Option<[Value; N]> {
        use core::array::from_fn;

        if vec.len() != N {
            self.collect_value_vec(vec);
            return None;
        }

        let mut iter = vec.drain(..);
        let array = from_fn(move |_| iter.next().unwrap());
        self.collect_value_vec(vec);
        Some(array)
    }

    pub fn collect(&mut self, value: Value) {
        use BuiltIn::*;

        match value.built_in {
            Str(RefIndex(index, _pd), rc) => {
                if Arc::strong_count(&rc) == 2 {
                    let slot = &mut self.str_store.slots[index];
                    let string = slot.take().unwrap().inner;
                    self.collect_string(string);
                }
            },
            Vec(RefIndex(index, _pd), rc) => {
                if Arc::strong_count(&rc) == 2 {
                    let slot = &mut self.vec_store.slots[index];
                    let vec = slot.take().unwrap().inner;
                    self.collect_value_vec(vec);
                }
            },
            Map(RefIndex(index, _pd), rc) => {
                if Arc::strong_count(&rc) == 2 {
                    let slot = &mut self.map_store.slots[index];
                    let map = slot.take().unwrap();
                    self.collect_value_vec(map.keys);
                    self.collect_value_vec(map.values);
                }
            },
            _other => (),
        }
    }

    pub fn collect_forgotten(&mut self, context: &Context) -> String {
        let mut report = String::new();

        for i in 0..self.str_store.slots.len() {
            let slot = &mut self.str_store.slots[i];

            if let Some(value) = collect_slot(slot, i, BuiltIn::Str) {
                report += "str: ";
                dump(&mut report, self, context, &value);
                report += "\n";
                self.collect(value);
                assert!(self.str_store.slots[i].is_none());
            }
        }

        for i in 0..self.vec_store.slots.len() {
            let slot = &mut self.vec_store.slots[i];

            if let Some(value) = collect_slot(slot, i, BuiltIn::Vec) {
                report += "vec: ";
                dump(&mut report, self, context, &value);
                report += "\n";
                self.collect(value);
                assert!(self.vec_store.slots[i].is_none());
            }
        }

        for i in 0..self.map_store.slots.len() {
            let slot = &mut self.map_store.slots[i];

            if let Some(value) = collect_slot(slot, i, BuiltIn::Map) {
                report += "map: ";
                dump(&mut report, self, context, &value);
                report += "\n";
                self.collect(value);
                assert!(self.map_store.slots[i].is_none());
            }
        }

        report
    }
}

impl<T: GetRefCount> fmt::Debug for RefIndex<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> Result<(), fmt::Error> {
        self.0.fmt(f)
    }
}

impl<T: GetRefCount> Clone for RefIndex<T> {
    fn clone(&self) -> Self {
        Self(self.0, PhantomData)
    }
}

impl<T: GetRefCount> Copy for RefIndex<T> { }
