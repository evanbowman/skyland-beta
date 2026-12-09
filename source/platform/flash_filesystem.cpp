////////////////////////////////////////////////////////////////////////////////
//
// Copyright (c) 2023 Evan Bowman
//
// This Source Code Form is subject to the terms of the Mozilla Public License,
// v. 2.0. If a copy of the MPL was not distributed with this file, You can
// obtain one at http://mozilla.org/MPL/2.0/. */
//
////////////////////////////////////////////////////////////////////////////////

#include "string.hpp"


#ifdef __TEST__

////////////////////////////////////////////////////////////////////////////////
//
// This section just includes the minimal setup recovered to bootstrap the
// platform class for regression testing. See below for actual implementation.
//
// NOTE: to compile the unit tests:
// g++ -std=c++17 flash_filesystem.cpp ../string.cpp ../../external/heatshrink/heatshrink_encoder.c ../../external/heatshrink/heatshrink_decoder.c -I ../ -I ../../external -g3 -D__FAKE_VECTOR__ -D__TEST__ -o fs_regression
// Run it from this directory, the tests read Skyland.regr_input.



#include <fstream>
#include <iostream>
#include <map>
#include <memory>
#include <set>
#include <string>



#define PLATFORM (*__platform__)

Platform* __platform__;


// Test harness for non-gba backtesting
class Platform
{

public:
    [[noreturn]] static void fatal(const char* str)
    {
        std::cerr << str << std::endl;
        exit(1);
    }


    ~Platform()
    {
        std::ofstream stream("Skyland" + output_,
                             std::ios::out | std::ios::binary);

        for (u8 byte : data_) {
            stream.write((const char*)&byte, 1);
        }
    }

    std::string input_;
    std::string output_;


    Platform(const std::string& input, const std::string& output)
        : input_(input), output_(output)
    {
        __platform__ = this;

        std::ifstream stream("Skyland" + input_,
                             std::ios::in | std::ios::binary);
        std::vector<uint8_t> contents((std::istreambuf_iterator<char>(stream)),
                                      std::istreambuf_iterator<char>());
        data_ = contents;

        // std::cout << "loaded data, size: " << data_.size() << std::endl;
    }


    static inline int erase_count_ = 0;
    static inline int oob_accesses_ = 0;

    bool out_of_bounds(u32 length, u32 offset)
    {
        if ((u64)offset + length > data_.size()) {
            if (oob_accesses_++ < 5) {
                std::cout << "save media access out of bounds! offset "
                          << offset << ", length " << length << std::endl;
            }
            return true;
        }
        return false;
    }


    void erase_save_sector()
    {
        ++erase_count_;
        auto cap = save_capacity();
        data_.clear();
        for (int i = 0; i < cap; ++i) {
            data_.push_back(0xff);
        }
    }


    void insert_save_byte(u32 offset)
    {
        auto iter = data_.begin() + offset;
        data_.insert(iter, 0xff);
    }


    static inline int write_count_ = 0;

    // Thrown once writes_until_power_loss_ writes have gone through.
    struct PowerLoss
    {
    };

    static inline int writes_until_power_loss_ = -1;
    static inline int bad_writes_ = 0;


    bool write_save_data(const void* data, u32 data_length, u32 offset)
    {
        ++write_count_;

        if (writes_until_power_loss_ == 0) {
            writes_until_power_loss_ = -1;
            throw PowerLoss{};
        } else if (writes_until_power_loss_ > 0) {
            --writes_until_power_loss_;
        }

        if (out_of_bounds(data_length, offset)) {
            return false;
        }

        if (offset % 2 not_eq 0 or data_length % 2 not_eq 0) {
            std::cout << "write size " << data_length << std::endl;
            std::cout << "bad flash write alignment" << std::endl;
        }

        for (u32 i = 0; i < data_length; ++i) {
            if (data_[offset + i] not_eq 0xff) {
                std::cout << "bad flash write to previously-written mem"
                          << std::endl;
                ++bad_writes_;
            }
            data_[offset + i] = ((u8*)data)[i];
        }
        return true;
    }


    bool read_save_data(void* buffer, u32 data_length, u32 offset)
    {
        if (out_of_bounds(data_length, offset)) {
            memset(buffer, 0xff, data_length);
            return false;
        }
        for (u32 i = 0; i < data_length; ++i) {
            ((u8*)buffer)[i] = data_[offset + i];
        }
        return true;
    }


    int save_capacity()
    {
        return data_.size();
    }


    static inline bool save_media_wears_ = true;

    bool save_media_wears()
    {
        return save_media_wears_;
    }


    u32 strlen(const char* str) const
    {
        return ::strlen(str);
    }


    void memset_words(void* dest, u8 byte, u32 word_count)
    {
        memset(dest, byte, word_count * sizeof(void*));
    }


    std::vector<uint8_t> data_;
};


inline void debug(const char* msg)
{
    std::cerr << msg << std::endl;
}
inline void info(const char* msg)
{
    std::cerr << msg << std::endl;
}
inline void warning(const char* msg)
{
    std::cerr << msg << std::endl;
}
inline void error(const char* msg)
{
    std::cerr << msg << std::endl;
}


#include "../compression.cpp"

#include "../memory/pool.cpp"
#include "../memory/sub_buffer.cpp"
#include "scratch_buffer.cpp"
#include "skyland/sharedVariable.hpp"

skyland::SharedVariable* skyland::SharedVariable::load(const char*)
{
    return nullptr;
}

void logic_error(const char* file, int line)
{
    std::cerr << "logic error: " << file << ":" << line << std::endl;
    exit(1);
}

#else
#include "platform/platform.hpp"
#endif // __TEST__

//
// Bootstrapped platform ends here. Actual code follows.
//
////////////////////////////////////////////////////////////////////////////////



#include "bloomFilter.hpp"
#include "compression.hpp"
#include "flash_filesystem.hpp"



////////////////////////////////////////////////////////////////////////////////


// PREAMBLE: I used to use a way more efficient journaled filesystem. But then I
// needed to support flash chips. So long to my beautiful filesystem, I'm using
// this flash implementation instead. Basically, flash chips support a limited
// number of write/erase cycles. After an erase cycle, bytes may only be written
// once, after which, a byte may not be written to the same address without
// erasing a whole 64kb sector of the cartridge rom. This log-structured
// filesystem always writes new data to the end of the filesystem memory, except
// for slots in the previous entries used for invalidating old versions of a
// file. When the fs runs out of space, it erases the whole save media and
// rewrites the data, compacted to remove gaps.



namespace flash_filesystem
{



// FIXME: re-enable the file present filter. It breaks regression for some
// reason... after working for years, it doesn't pass some of the test cases
// that I wrote for it. Too bad...
// static BloomFilter<512> file_present_filter;



void __path_cache_insert(const char* path)
{
    // file_present_filter.insert(path, strlen(path));
}



void __path_cache_create()
{
    // file_present_filter.clear();

    // walk([&](const char* path) { __path_cache_insert(path); });
}



void __path_cache_destroy()
{
    // file_present_filter.clear();
}



bool __path_cache_file_exists_maybe(const char* file_name)
{
    // return file_present_filter.exists(file_name, strlen(file_name));
    return true;
}



static const u8 crc8_table[] = {
    0,   49,  98,  83,  196, 245, 166, 151, 185, 136, 219, 234, 125, 76,  31,
    46,  67,  114, 33,  16,  135, 182, 229, 212, 250, 203, 152, 169, 62,  15,
    92,  109, 134, 183, 228, 213, 66,  115, 32,  17,  63,  14,  93,  108, 251,
    202, 153, 168, 197, 244, 167, 150, 1,   48,  99,  82,  124, 77,  30,  47,
    184, 137, 218, 235, 61,  12,  95,  110, 249, 200, 155, 170, 132, 181, 230,
    215, 64,  113, 34,  19,  126, 79,  28,  45,  186, 139, 216, 233, 199, 246,
    165, 148, 3,   50,  97,  80,  187, 138, 217, 232, 127, 78,  29,  44,  2,
    51,  96,  81,  198, 247, 164, 149, 248, 201, 154, 171, 60,  13,  94,  111,
    65,  112, 35,  18,  133, 180, 231, 214, 122, 75,  24,  41,  190, 143, 220,
    237, 195, 242, 161, 144, 7,   54,  101, 84,  57,  8,   91,  106, 253, 204,
    159, 174, 128, 177, 226, 211, 68,  117, 38,  23,  252, 205, 158, 175, 56,
    9,   90,  107, 69,  116, 39,  22,  129, 176, 227, 210, 191, 142, 221, 236,
    123, 74,  25,  40,  6,   55,  100, 85,  194, 243, 160, 145, 71,  118, 37,
    20,  131, 178, 225, 208, 254, 207, 156, 173, 58,  11,  88,  105, 4,   53,
    102, 87,  192, 241, 162, 147, 189, 140, 223, 238, 121, 72,  27,  42,  193,
    240, 163, 146, 5,   52,  103, 86,  120, 73,  26,  43,  188, 141, 222, 239,
    130, 179, 224, 209, 70,  119, 36,  21,  59,  10,  89,  104, 255, 206, 157,
    172};



struct Root
{
    static constexpr const char* magic_val = "_FS3_LOG";

    u8 magic_[8];
};



struct Record
{
    // NOTE: u16 because our flash chip writes in halfwords.
    enum InvalidateStatus : u16 {
        // A flash erase will set all values in a sector to 0xffff. This is
        // simply how flash storage works. A flash write can only change bits
        // from one to zero, an erase operation sets all bits in a flash sector
        // to one.
        valid = 0xffff,
        invalid = 0x0000
    };

    // NOTE: Don't write this field until you want to invalidate an entry. I
    // mean, no value can be copied to the address of this value, not even
    // InvalidateStatus::valid. On some flash chips, you get one write per
    // address, then the system locks up if you attempt to overwrite anything.
    HostInteger<u16> invalidate_;

    struct FileInfo
    {
        // Crc of the file data. Maybe I should have included the FileInfo in
        // the crc as well. But the file info contains the crc, so I skipped it
        // at the time.
        u8 crc_;

        enum Flags0 {
            // Pad the end of the record to bring it's byte count up to an even
            // size, thus aligning the next record at a halfword boundary.
            has_end_padding = (1 << 0),

            // The file data is compressed. Needs to be decompressed when read.
            compressed = (1 << 1),
        };

        u8 flags_[2];

        u8 name_length_;
        host_u16 data_length_;

        // NOTE: appended data:
        //
        // char name_[name_length_];
        // char padding_[0 or 1];
        // char data_[data_length_];
        // char padding_[0 or 1];
    } file_info_;

    static_assert(sizeof(invalidate_) % 2 == 0 and sizeof(FileInfo) % 2 == 0,
                  "Flash writes require halfword granularity. Struct must be "
                  "neatly halfword copyable.");


    u32 appended_size() const
    {
        return file_info_.name_length_ + file_info_.data_length_.get();
    }


    u32 full_size() const
    {
        return sizeof(Record) + appended_size();
    }
};



static u32 disk_capacity = 0;



// Reading in blocks avoids the per-call overhead of read_save_data(), which
// on 128kb flash chips includes a bank switch command.
template <typename F>
static void read_bytes(u32 offset, u32 length, F&& callback)
{
    u8 block[64];
    while (length) {
        const u32 count = length < sizeof block ? length : sizeof block;
        PLATFORM.read_save_data(block, count, offset);
        for (u32 i = 0; i < count; ++i) {
            callback(block[i]);
        }
        offset += count;
        length -= count;
    }
}
static u32 start_offset = 0;
static u32 end_offset = 0;
static u32 gap_space = 0;
static bool fs_lock = false;



struct AutoreleaseLock
{
    bool has_lock_ = false;


    AutoreleaseLock() = default;


    AutoreleaseLock(const AutoreleaseLock&) = delete;


    bool acquire()
    {
        if (fs_lock) {
            return false;
        }
        fs_lock = true;
        has_lock_ = true;
        return true;
    }


    ~AutoreleaseLock()
    {
        if (has_lock_) {
            fs_lock = false;
        }
    }
};



void destroy()
{
    PLATFORM.erase_save_sector();
}



u32 sector_used()
{
    return end_offset - start_offset;
}



u32 sector_avail()
{
    return end_offset < disk_capacity ? disk_capacity - end_offset : 0;
}



Statistics statistics()
{
    Statistics ret;
    ret.bytes_used_ = sector_used() - gap_space;
    ret.bytes_available_ = sector_avail() + gap_space;

    return ret;
}



Root load_root()
{
    Root root;
    PLATFORM.read_save_data(&root, sizeof root, start_offset);

    return root;
}



static void init_root(Root& root)
{
    memcpy(root.magic_, Root::magic_val, 8);
    PLATFORM.write_save_data(&root, sizeof root, start_offset);
}



static void compact(u32 reserve = 0);



static bool invalidate_copies(const char* path, int keep_offset);



// A store writes the new copy of a file before invalidating the old one. If
// power was lost in between, the last record in the log is the new copy, and
// the old copy is still valid.
static void invalidate_superseded_copies()
{
    auto offset = start_offset + sizeof(Root);

    int last_offset = -1;
    Record last;

    while (offset < end_offset) {
        Record r;
        PLATFORM.read_save_data(&r, sizeof r, offset);

        if (r.file_info_.name_length_ == 0xff) {
            break;
        }

        last_offset = offset;
        last = r;

        offset += r.full_size();
    }

    if (last_offset == -1 or
        last.invalidate_.get() not_eq Record::InvalidateStatus::valid or
        last.file_info_.name_length_ > FS_MAX_PATH) {
        return;
    }

    char file_name[FS_MAX_PATH + 1];
    PLATFORM.read_save_data(
        file_name, last.file_info_.name_length_, last_offset + sizeof last);
    file_name[last.file_info_.name_length_] = '\0';

    if (invalidate_copies(file_name, last_offset)) {
        info(format("recovered interrupted write to %", file_name));
    }
}



static bool is_path_bad(const char* name)
{
    if (*name not_eq '/') {
        // If a path does not start at the filesystem root, it is automatically
        // bad.
        return true;
    }

    while (*name not_eq '\0') {
        if (*name < 0) {
            return true;
        }
        ++name;
    }

    return false;
}



InitStatus initialize(const InitConfig& conf)
{
    u32 offset = conf.offset_;

    if (offset % 2 not_eq 0) {
        return failed;
    }

    if (PLATFORM.save_capacity() == 0) {
        return initialized;
    }

    start_offset = offset;

    disk_capacity = PLATFORM.save_capacity();
    disk_capacity -= start_offset;

    auto root = load_root();
    if (memcmp(root.magic_, Root::magic_val, 8) not_eq 0) {
        PLATFORM.erase_save_sector();

        init_root(root);

        end_offset = start_offset + sizeof root;

        __path_cache_create();

        return initialized;
    }

    info("flash fs found root...");

    offset += sizeof(Root);

    bool reformat = false;
    while (true) {
        if (offset % 2 not_eq 0) {
            info("warning: bad filesystem alignment!");
        }

        Record r;
        PLATFORM.read_save_data(&r, sizeof r, offset);

        if (r.file_info_.name_length_ == 0xff) {
            // Uninitialized, as it holds the default flash erase value.
            // Uninitialzied name length indicates an unwritten record, i.e. the
            // end of the sector.
            break;
        }

        // NOTE: stores leave room for a record header after the end of the log,
        // which readers read to find the end.
        u32 record_end = offset + r.full_size();
        if (record_end + sizeof(Record) > disk_capacity) {
            info("record extends past end of save media, reformatting");
            reformat = true;
            break;
        }

        // NOTE: everything else trusts the name length, and reads names into
        // FS_MAX_PATH sized buffers.
        if (r.file_info_.name_length_ == 0 or
            r.file_info_.name_length_ > FS_MAX_PATH) {
            info("bad record name length, reformatting");
            reformat = true;
            break;
        }

        // NOTE: the flags aren't covered by the crc, and reads drop the padding
        // byte, which an empty record doesn't have.
        if ((r.file_info_.flags_[0] &
             Record::FileInfo::Flags0::has_end_padding) and
            r.file_info_.data_length_.get() == 0) {
            info("bad record padding, reformatting");
            reformat = true;
            break;
        }

        u8 crc8 = 0;
        read_bytes(offset + sizeof r + r.file_info_.name_length_,
                   r.file_info_.data_length_.get(),
                   [&crc8](u8 val) { crc8 = crc8_table[val ^ crc8]; });

        if (crc8 not_eq r.file_info_.crc_) {
            // A record has an invalid crc. We'll try to reformat the filesystem
            // and maybe it'll be fixed. I don't know how this can even happen
            // in the first place.
            // NOTE: The filesystem library should not corrupt memory in this
            // way. But the filesystem data blob should be considered an
            // external input to the program and checked for all classes of
            // errors.
            info(format(
                "bad crc! expected: %, got: %", r.file_info_.crc_, crc8));
            reformat = true;
            break;
        }

        if (r.invalidate_.get() not_eq Record::InvalidateStatus::valid) {
            gap_space += r.full_size();
        }

        offset += r.full_size();
    }
    end_offset = offset;

    // Now... we want to scan the rest of the unused portion of the flash
    // filesystem. If any byte is not 0xff, the bit must have been flipped
    // somehow, by, idk, cosmic radiation or something. A successive write to an
    // address in some flash controllers will brick the system, so we want to
    // erase and rewrite the sector in this case.
    bool flipped = false;
    if (end_offset < disk_capacity) {
        read_bytes(end_offset, disk_capacity - end_offset, [&flipped](u8 val) {
            flipped = flipped or val not_eq 0xff;
        });
    }
    if (flipped) {
        info("trailing bits unexpectedly flipped!?");
        reformat = true;
    }
    if (reformat) {
        compact();
    }

    invalidate_superseded_copies();

    __path_cache_create();

    auto stat = [&] {
        info(format("flash fs init: begin: %, end: %, gaps: %",
                    start_offset,
                    end_offset,
                    gap_space));
    };

    stat();
    Vector<StringBuffer<256>> bad_files;
    walk([&](const char* name, u32) {
        if (is_path_bad(name)) {
            bad_files.push_back(name);
            info(format("encountered bad file %, size %. "
                        "Attempting recovery...",
                        name,
                        file_size(name)));
        }
    });
    for (auto& f : bad_files) {
        unlink_file(f.c_str());
    }
    if (bad_files.size() not_eq 0) {
        bad_files.clear();
        compact();
        stat();
    }
    return already_initialized;
}



void walk(Function<8 * sizeof(void*), void(const char*, u32)> callback)
{
    auto offset = start_offset;

    offset += sizeof(Root);

    while (true) {
        Record r;
        PLATFORM.read_save_data(&r, sizeof r, offset);

        if (r.file_info_.name_length_ == 0xff) {
            // uninitialized, as it holds the default flash erase value.
            break;
        }

        offset += sizeof r;

        char file_name[FS_MAX_PATH + 1];
        memset(file_name, 0, FS_MAX_PATH + 1);

        PLATFORM.read_save_data(&file_name, r.file_info_.name_length_, offset);


        if (r.invalidate_.get() == Record::InvalidateStatus::valid) {
            u32 size = (sizeof r) + r.file_info_.name_length_ +
                       r.file_info_.data_length_.get();
            callback(file_name, size);
        } else {
            // #ifdef __TEST__
            //             callback(("(INVALID)" + std::string(file_name)).c_str());
            // #endif
        }

        offset += r.appended_size();
    }
}



int file_revisions(const char* path)
{
    int rev_count = 0;

    auto offset = start_offset;
    offset += sizeof(Root);

    while (true) {
        Record r;

        PLATFORM.read_save_data(&r, sizeof r, offset);

        if (r.file_info_.name_length_ == 0xff) {
            break;
        }

        offset += sizeof r;
        char file_name[FS_MAX_PATH + 1];
        memset(file_name, 0, FS_MAX_PATH + 1);

        PLATFORM.read_save_data(&file_name, r.file_info_.name_length_, offset);

        if (str_eq(path, file_name)) {
            ++rev_count;
        }

        offset += r.appended_size();
    }

    return rev_count;
}



int find_file(const char* path, Record& result)
{
    auto offset = start_offset;
    offset += sizeof(Root);

    while (true) {
        Record r;
        const auto record_offset = offset;

        PLATFORM.read_save_data(&r, sizeof r, offset);

        if (r.file_info_.name_length_ == 0xff) {
            // uninitialized, as it holds the default flash erase value.
            // i.e. we're at the end of the filesystem storage. Nothing's been
            // written here. We're using the name_length value as an identity
            // test for file block presence, so we don't need to store another
            // field, but obviously this prevents us from storing a file with
            // name length == 255.
            break;
        }

        offset += sizeof r;

        if (r.invalidate_.get() == Record::InvalidateStatus::valid) {

            char file_name[FS_MAX_PATH + 1];
            PLATFORM.read_save_data(
                file_name, r.file_info_.name_length_, offset);
            file_name[r.file_info_.name_length_] = '\0';

            if (str_eq(path, file_name)) {
                result = r;
                return record_offset;
            }
        }

        offset += r.appended_size();
    }

    return -1;
}



static int find_revision(const char* path, int revision, Record& result);



Optional<RevisionPath> parse_revision_path(const char* path)
{
    const char* sep = nullptr;
    for (auto p = path; *p not_eq '\0'; ++p) {
        if (*p == ';') {
            sep = p;
        }
    }

    if (not sep or sep == path or sep - path > max_path) {
        return std::nullopt;
    }

    auto num = sep + 1;
    int revision = 0;
    if (str_eq(num, "0")) {
        revision = 0;
    } else if (*num == '-' and num[1] not_eq '\0') {
        for (auto d = num + 1; *d not_eq '\0'; ++d) {
            if (*d < '0' or *d > '9' or revision > 100000) {
                return std::nullopt;
            }
            revision = revision * 10 + (*d - '0');
        }
    } else {
        return std::nullopt;
    }

    RevisionPath result;
    for (auto p = path; p not_eq sep; ++p) {
        result.path_.push_back(*p);
    }
    result.revision_ = revision;

    return result;
}



bool file_exists(const char* path)
{
    if (not __path_cache_file_exists_maybe(path)) {
        return false;
    }

    Record r;

    if (auto rp = parse_revision_path(path)) {
        return find_revision(rp->path_.c_str(), rp->revision_, r) not_eq -1;
    }

    return find_file(path, r) not_eq -1;
}



// Invalidates copies of path preceding keep_offset, or all copies for -1.
static bool invalidate_copies(const char* path, int keep_offset)
{
    Record r;

    bool freed = false;

    auto off = find_file(path, r);
    while (off not_eq -1 and off not_eq keep_offset) {
        // NOTE: first byte of record holds invalidate bytes.
        static_assert(sizeof(Record) == sizeof(Record::FileInfo) + 2);
        auto stat = Record::InvalidateStatus::invalid;
        PLATFORM.write_save_data(&stat, 2, off);

        gap_space += r.full_size();
        freed = true;

        off = find_file(path, r);
    }

    return freed;
}



void unlink_file(const char* path)
{
    AutoreleaseLock guard;
    if (not guard.acquire()) {
        return;
    }

    if (not __path_cache_file_exists_maybe(path)) {
        return;
    }

    if (invalidate_copies(path, -1)) {
        __path_cache_destroy();
        __path_cache_create();
    }
}



template <typename F> static void scan_records(u32 offset, F&& callback)
{
    while (offset < end_offset) {
        Record r;
        PLATFORM.read_save_data(&r, sizeof r, offset);

        if (r.file_info_.name_length_ == 0xff or
            r.file_info_.name_length_ > FS_MAX_PATH) {
            break;
        }

        char name[FS_MAX_PATH + 1];
        PLATFORM.read_save_data(name, r.file_info_.name_length_, offset + sizeof r);
        name[r.file_info_.name_length_] = '\0';

        callback(offset, r, name);

        offset += r.full_size();
    }
}



static u32 log_begin()
{
    return start_offset + sizeof(Root);
}



// Writes a record's header, after the rest of the record, with the name length
// last. Until then, the record reads as the end of the log, so a power loss
// can't leave a partly written record that looks valid. Returns the number of
// failed writes.
static int write_record_header(const Record& r, u32 record_offset)
{
    static_assert(sizeof(Record) == 8 and
                  offsetof(Record::FileInfo, name_length_) == 3 and
                  offsetof(Record::FileInfo, data_length_) == 4);

    int errors = 0;
    auto field = [&](u32 offset) {
        if (not PLATFORM.write_save_data(
                (const u8*)&r + offset, 2, record_offset + offset)) {
            ++errors;
        }
    };

    field(2); // crc_, flags_[0]
    field(6); // data_length_
    if (r.invalidate_.get() not_eq Record::InvalidateStatus::valid) {
        // Only for revisions retained by compaction. Live records leave this
        // unwritten, as invalidating them later needs to write it.
        field(0);
    }
    field(4); // flags_[1], name_length_

    return errors;
}



static u32 path_hash(const char* path)
{
    u32 hash = 2166136261u;
    for (; *path not_eq '\0'; ++path) {
        hash = (hash ^ (u8)*path) * 16777619u;
    }
    return hash;
}



// On save media without limited erase cycles, compaction keeps up to this many
// dead records of each file, so that old revisions survive. Retained revisions
// use at most half of the free space, so that compaction doesn't run on nearly
// every write.
static constexpr int retained_revisions = 3;



// Ok, now we need to copy every non-dead chunk in the filesystem into ram,
// erase the flash sector, and write it back... The reserve parameter is space
// that must remain free afterwards, which retained revisions may not use.
static void compact(u32 reserve)
{
    info("flash fs start compaction...");

    struct DeadCount
    {
        u32 hash_;
        u16 total_;
        u16 seen_;
    };
    Vector<DeadCount> dead;

    auto dead_count = [&dead](const char* name) -> DeadCount* {
        auto hash = path_hash(name);
        for (auto& d : dead) {
            if (d.hash_ == hash) {
                return &d;
            }
        }
        return nullptr;
    };

    // Dead records with a rank (counting from the newest dead record of their
    // file) up to keep_rank survive compaction.
    int keep_rank = 0;

    if (not PLATFORM.save_media_wears()) {
        u32 live_bytes = 0;
        scan_records(log_begin(), [&](u32, Record& r, const char* name) {
            if (r.invalidate_.get() == Record::InvalidateStatus::valid) {
                live_bytes += r.full_size();
            } else if (auto d = dead_count(name)) {
                ++d->total_;
            } else {
                dead.push_back({path_hash(name), 1, 0});
            }
        });

        u32 rank_bytes[retained_revisions] = {};
        scan_records(log_begin(), [&](u32, Record& r, const char* name) {
            if (r.invalidate_.get() not_eq Record::InvalidateStatus::valid) {
                auto d = dead_count(name);
                int rank = d->total_ - d->seen_++;
                if (rank <= retained_revisions) {
                    rank_bytes[rank - 1] += r.full_size();
                }
            }
        });
        for (auto& d : dead) {
            d.seen_ = 0;
        }

        int free = (int)disk_capacity - (int)(log_begin() + live_bytes);
        int budget = free / 2;
        int fit = free - (int)(reserve + sizeof(Record)) - 1;
        if (fit < budget) {
            budget = fit;
        }

        int total = 0;
        for (int i = 0; i < retained_revisions; ++i) {
            total += rank_bytes[i];
            if (total > budget) {
                break;
            }
            keep_rank = i + 1;
        }
    }

    u32 retained_bytes = 0;

    Vector<char> data;

    auto offset = start_offset;
    offset += sizeof(Root);

    while (true) {
        Record r;
        PLATFORM.read_save_data(&r, sizeof r, offset);

        if (r.file_info_.name_length_ == 0xff or offset >= end_offset) {
            // uninitialized, as it holds the default flash erase value.
            break;
        }

        offset += sizeof r;

        char file_name[FS_MAX_PATH + 1];
        memset(file_name, 0, FS_MAX_PATH + 1);

        PLATFORM.read_save_data(&file_name, r.file_info_.name_length_, offset);

        const bool live =
            r.invalidate_.get() == Record::InvalidateStatus::valid;

        bool retain = false;
        if (not live and keep_rank) {
            if (auto d = dead_count(file_name)) {
                retain = d->total_ - d->seen_++ <= keep_rank;
            }
        }

        if (live or retain) {
            if (retain) {
                retained_bytes += r.full_size();
            }
            for (u32 i = 0; i < sizeof r; ++i) {
                data.push_back(((u8*)&r)[i]);
            }
            for (int i = 0; i < r.file_info_.name_length_; ++i) {
                data.push_back(file_name[i]);
            }
            offset += r.file_info_.name_length_;
            read_bytes(offset, r.file_info_.data_length_.get(), [&data](u8 val) {
                data.push_back(val);
            });
            offset += r.file_info_.data_length_.get();
        } else {
            offset += r.appended_size();
        }
    }

    PLATFORM.erase_save_sector();

    // The root goes first, so that a power loss during write-back leaves a valid
    // log of the records written so far. The next boot sees non-0xff bytes past
    // the end of the log, and compacts away anything partially written. See
    // write_record_header().
    Root root;
    init_root(root);

    u32 write_offset = log_begin();
    Buffer<u8, 64> buffer;

    auto flush = [&] {
        if (buffer.empty()) {
            return;
        }
        PLATFORM.write_save_data(buffer.data(), buffer.size(), write_offset);
        write_offset += buffer.size();
        buffer.clear();
    };

    // NOTE: Vector::operator[] walks the chunk list from the start, so iterate.
    auto it = data.begin();
    const auto data_end = data.end();
    while (it not_eq data_end) {
        Record r;
        for (u32 i = 0; i < sizeof r; ++i, ++it) {
            ((u8*)&r)[i] = *it;
        }

        const u32 record_offset = write_offset;
        write_offset += sizeof r;

        for (u32 i = 0; i < r.appended_size(); ++i, ++it) {
            if (buffer.full()) {
                flush();
            }
            buffer.push_back(*it);
        }
        flush();

        write_record_header(r, record_offset);
    }

    end_offset = write_offset;
    gap_space = retained_bytes;

    info("flash fs completed compaction!");
}



static int batch_write(u32& offset,
                       Vector<char>::Iterator begin,
                       Vector<char>::Iterator end)
{
    constexpr int batch_size = 64;

    Buffer<u8, batch_size> queue;

    int errors = 0;

    auto flush = [&] {
        if (queue.empty()) {
            return;
        }
        bool success =
            PLATFORM.write_save_data(queue.data(), queue.size(), offset);

        if (not success) {
            ++errors;
        }

        offset += queue.size();
        queue.clear();
    };

    while (begin not_eq end) {
        if (queue.full()) {
            flush();
        }

        queue.push_back(*begin);
        ++begin;
    }

    flush();

    return errors;
}



bool store_file_data(const char* path,
                     Vector<char>& file_data,
                     const StorageOptions& opts)
{
    // NOTE: ';' is reserved for naming revisions, see parse_revision_path(). We
    // don't reject it in is_path_bad(), as initialize() would delete any
    // existing files with such names.
    bool reserved_char = false;
    for (auto p = path; *p not_eq '\0'; ++p) {
        reserved_char = reserved_char or *p == ';';
    }

    if (is_path_bad(path) or reserved_char or
        PLATFORM.strlen(path) > FS_MAX_PATH) {
        info(format("invalid file name! %", path));
        return false;
    }

    // Append a new file to the end of the filesystem log.

    Vector<char> comp_buffer;
    if (opts.use_compression_) {
        compress(file_data, comp_buffer);
    }

    const bool compress_file = opts.use_compression_;

    auto& input = compress_file ? comp_buffer : file_data;

    bool input_padding = false;
    if (input.size() % 2 not_eq 0) {
        // On the gameboy advance, commodity flash carts can be written only in
        // halfwords (two bytes), so we need to pad the data size to a multiple
        // of two, to ensure that all data has two-byte alignment.
        input.push_back(0);
        input_padding = true;
    }

    if (input.size() > 0xffff) {
        // Too large for Record::FileInfo::data_length_.
        if (input_padding) {
            input.pop_back();
        }
        return false;
    }


    auto path_len = PLATFORM.strlen(path);
    u8 path_padding = 0;
    if (path_len % 2 not_eq 0) {
        // Add an extra null byte to the end, to bring total size up to a
        // multiple of two.
        path_padding = 1;
    }

    const auto path_total = path_len + path_padding;

    const u32 required_space = input.size() + path_total + sizeof(Record);
    const u32 avail_space =
        sector_avail() > sizeof(Record) ? sector_avail() - sizeof(Record) : 0;

    auto existing_size = file_size(path);
    // The file already exists. We will unlink it, allowing us to count the
    // existing size toward the available space.
    if (existing_size) {
        existing_size += sizeof(Record) + path_total;
    }

    if (required_space >= avail_space) {
        if (avail_space + gap_space > required_space) {
            // The existing copy survives compaction, so the overwrite below
            // stays safe against power loss.
            compact(required_space);
        } else if (avail_space + gap_space + existing_size > required_space) {
            // Only fits if we reclaim the existing copy's space, so this case
            // isn't safe against power loss.
            unlink_file(path);
            compact(required_space);
        } else {
            // NOTE: don't unlink the existing file, we don't have enough space
            // to store the replacement.
            if (input_padding) {
                input.pop_back();
            }
            return false;
        }
    }

    // NOTE: the old copy is invalidated only after the new one is fully
    // written, so a power loss can't lose the file. See
    // invalidate_superseded_copies().

    AutoreleaseLock guard;
    if (not guard.acquire()) {
        return false;
    }

    u8 crc8 = 0;
    for (char c : input) {
        crc8 = crc8_table[((u8)c) ^ crc8];
    }

    // info( format("calculated crc %", crc8));

    const auto record_offset = end_offset;
    u32 off = record_offset + sizeof(Record);

    Record::FileInfo info;
    info.crc_ = crc8;
    info.name_length_ = path_total;
    info.data_length_.set(input.size());

    info.flags_[0] = 0;
    info.flags_[1] = 0;

    if (input_padding) {
        info.flags_[0] |= Record::FileInfo::Flags0::has_end_padding;
    }
    if (compress_file) {
        info.flags_[0] |= Record::FileInfo::Flags0::compressed;
    }

    int write_errors = 0;

    char file_name[FS_MAX_PATH + 1];
    memset(file_name, 0, FS_MAX_PATH + 1);
    memcpy(file_name, path, path_len);

    if (not PLATFORM.write_save_data(file_name, path_total, off)) {
        ++write_errors;
    }
    off += path_total;


    write_errors += batch_write(off, input.begin(), input.end());

    Record r;
    r.invalidate_.set(Record::InvalidateStatus::valid);
    r.file_info_ = info;
    write_errors += write_record_header(r, record_offset);

    end_offset = off;

    invalidate_copies(path, record_offset);

    __path_cache_insert(path);

    if (input_padding) {
        input.pop_back();
    }

    if (write_errors) {
        // NOTE: write errors indicate that a simultaneous writeback to flash
        // did not work correctly. The data is still stored correctly in SRAM,
        // so future calls to Platform::read_save_data() will work correctly.
        // However, we do want the data to be persisted correctly in flash, so
        // let's try running a compaction operation, which erases the flash chip
        // and writes sram contents back to the flash device. Hopefully doing
        // this will free up any stuck bits.

        ::info("bad flash checksum detected, rewriting sector...");

        compact();
    }

    return true;
}



u32 file_size(const char* path)
{
    if (not __path_cache_file_exists_maybe(path)) {
        return 0;
    }

    Record r;

    auto offset = find_file(path, r);
    if (offset == -1) {
        return 0;
    }

    return r.file_info_.data_length_.get();
}



static u32 read_record_data(int offset, const Record& r, Vector<char>& output)
{
    offset += sizeof r;
    offset += r.file_info_.name_length_;

    read_bytes(offset, r.file_info_.data_length_.get(), [&output](u8 val) {
        output.push_back(val);
    });

    if (r.file_info_.flags_[0] & Record::FileInfo::Flags0::has_end_padding) {
        output.pop_back();
    }

    if (r.file_info_.flags_[0] & Record::FileInfo::Flags0::compressed) {
        Vector<char> decomp;
        decompress(output, decomp);
        output.clear();
        for (char c : decomp) {
            output.push_back(c);
        }
    }

    return output.size();
}



u32 read_file_data(const char* path, Vector<char>& output)
{
    if (not __path_cache_file_exists_maybe(path)) {
        return 0;
    }

    if (auto rp = parse_revision_path(path)) {
        return read_file_revision(rp->path_.c_str(), rp->revision_, output);
    }

    Record r;

    auto offset = find_file(path, r);
    if (offset == -1) {
        return 0;
    }

    return read_record_data(offset, r, output);
}



bool copy_file(const char* from_path, const char* to_path)
{
    if (not file_exists(from_path)) {
        return false;
    }

    Vector<char> contents;
    read_file_data(from_path, contents);
    return store_file_data(to_path, contents);
}



bool move_file(const char* from_path, const char* to_path)
{
    if (str_eq(from_path, to_path)) {
        return file_exists(from_path);
    }

    if (copy_file(from_path, to_path)) {
        unlink_file(from_path);
        return true;
    }

    return false;
}



void walk_revisions(const char* path, RevisionCallback callback)
{
    int index = file_revisions(path) - 1;

    scan_records(log_begin(), [&](u32 off, Record& r, const char* name) {
        if (str_eq(name, path)) {
            RevisionInfo info;
            info.index_ = index--;
            info.log_position_ = off;
            info.size_ = r.file_info_.data_length_.get();
            info.live_ = r.invalidate_.get() == Record::InvalidateStatus::valid;
            info.compressed_ =
                r.file_info_.flags_[0] & Record::FileInfo::Flags0::compressed;
            callback(info);
        }
    });
}



static int find_revision(const char* path, int revision, Record& result)
{
    int skip = file_revisions(path) - 1 - revision;
    if (revision < 0 or skip < 0) {
        return -1;
    }

    int found = -1;
    scan_records(log_begin(), [&](u32 off, Record& r, const char* name) {
        if (found == -1 and str_eq(name, path) and skip-- == 0) {
            found = off;
            result = r;
        }
    });

    return found;
}



u32 read_file_revision(const char* path, int revision, Vector<char>& output)
{
    Record r;
    auto off = find_revision(path, revision, r);
    if (off == -1) {
        return 0;
    }

    return read_record_data(off, r, output);
}



bool restore_file_revision(const char* path, int revision)
{
    Record r;
    auto off = find_revision(path, revision, r);
    if (off == -1) {
        return false;
    }

    if (r.invalidate_.get() == Record::InvalidateStatus::valid) {
        return true;
    }

    Vector<char> data;
    read_record_data(off, r, data);

    StorageOptions opts;
    opts.use_compression_ =
        r.file_info_.flags_[0] & Record::FileInfo::Flags0::compressed;

    return store_file_data(path, data, opts);
}



static void read_record_name(u32 offset, char (&name)[FS_MAX_PATH + 1])
{
    Record r;
    PLATFORM.read_save_data(&r, sizeof r, offset);
    PLATFORM.read_save_data(name, r.file_info_.name_length_, offset + sizeof r);
    name[r.file_info_.name_length_] = '\0';
}



void walk_deleted(Function<8 * sizeof(void*), void(const char*, u32)> callback)
{
    struct File
    {
        u32 hash_;
        u32 newest_;
        u32 size_;
        bool live_;
    };
    Vector<File> files;

    char other[FS_MAX_PATH + 1];

    scan_records(log_begin(), [&](u32 off, Record& r, const char* name) {
        const auto hash = path_hash(name);

        File* file = nullptr;
        for (auto& f : files) {
            if (f.hash_ == hash) {
                read_record_name(f.newest_, other);
                if (str_eq(name, other)) {
                    file = &f;
                    break;
                }
            }
        }

        if (not file) {
            files.push_back({hash, off, 0, false});
            file = &files.back();
        }

        file->newest_ = off;
        file->size_ = r.file_info_.data_length_.get();
        file->live_ = file->live_ or
                      r.invalidate_.get() == Record::InvalidateStatus::valid;
    });

    // Report in log order of each file's newest record.
    u32 last = 0;
    while (true) {
        File* next = nullptr;
        for (auto& f : files) {
            if (not f.live_ and f.newest_ > last and
                (not next or f.newest_ < next->newest_)) {
                next = &f;
            }
        }
        if (not next) {
            break;
        }
        last = next->newest_;
        read_record_name(next->newest_, other);
        callback(other, next->size_);
    }
}



} // namespace flash_filesystem



#ifdef __TEST__


void arabic__to_string(int num, char* buffer, int base)
{
    int i = 0;
    bool is_negative = false;

    if (num == 0) {
        buffer[i++] = '0';
        buffer[i] = '\0';
        return;
    }

    // Based on the behavior of itoa()
    if (num < 0 && base == 10) {
        is_negative = true;
        num = -num;
    }

    while (num != 0) {
        int rem = num % base;
        buffer[i++] = (rem > 9) ? (rem - 10) + 'a' : rem + '0';
        num = num / base;
    }

    if (is_negative) {
        buffer[i++] = '-';
    }

    buffer[i] = '\0';

    str_reverse(buffer, i);

    return;
}



namespace flash_filesystem
{



void reset()
{
    start_offset = 0;
    end_offset = 0;
    gap_space = 0;
}



u32 expected_compacted_end()
{
    u32 total = start_offset + sizeof(Root);
    walk([&total](const char*, u32 size) { total += size; });
    return total;
}



bool basic_readwrite()
{
    Platform pfrm(".regr_input", ".regr_output");
    initialize({.offset_ = 8});

    Vector<char> v1;
    for (int i = 0; i < 21; ++i) {
        v1.push_back('a');
    }

    flash_filesystem::store_file_data("/tmp/rwtest.dat", v1);

    Vector<char> v2;

    flash_filesystem::read_file_data("/tmp/rwtest.dat", v2);

    if (v1.size() not_eq v2.size()) {
        return false;
    }

    for (u32 i = 0; i < v1.size(); ++i) {
        if (v1[i] not_eq v2[i]) {
            return false;
        }
    }

    return true;
}



bool persistence()
{
    Vector<char> v1;
    for (int i = 0; i < 21; ++i) {
        v1.push_back('a');
    }

    Vector<char> v2;
    for (int i = 0; i < 20; ++i) {
        v1.push_back('b');
    }

    {
        Platform pfrm(".regr_input", ".regr_output");
        initialize({.offset_ = 8});

        flash_filesystem::store_file_data("/tmp/ptest.dat", v1);
        flash_filesystem::store_file_data("/tmp/ptest2.dat", v2);
    }

    {
        reset();
        Platform pfrm(".regr_output", ".regr_output2");
        initialize({.offset_ = 8});

        Vector<char> v1_1;
        Vector<char> v2_1;

        flash_filesystem::read_file_data("/tmp/ptest.dat", v1_1);
        flash_filesystem::read_file_data("/tmp/ptest2.dat", v2_1);

        if (v1_1.size() not_eq v1.size() or v2_1.size() not_eq v2.size()) {
            return false;
        }

        for (u32 i = 0; i < v1.size(); ++i) {
            if (v1_1[i] not_eq v1[i]) {
                return false;
            }
        }

        for (u32 i = 0; i < v2.size(); ++i) {
            if (v2_1[i] not_eq v2[i]) {
                return false;
            }
        }
    }

    return true;
}



bool compaction()
{
    Buffer<std::pair<StringBuffer<68>, Vector<char>>, 64> files;
    u32 expected_end = 0;

    {
        Platform pfrm(".regr_input", ".regr_output");
        initialize({.offset_ = 8});

        walk([&files](const char* path, u32) {
            files.emplace_back();
            files.back().first = path;
            read_file_data(path, files.back().second);
            std::cout << path << ", " << files.back().second.size()
                      << std::endl;
        });

        expected_end = expected_compacted_end();

        compact();

        for (auto& kvp : files) {
            Vector<char> data;
            read_file_data(kvp.first.c_str(), data);

            if (data.size() not_eq kvp.second.size()) {
                puts("here");
                return false;
            }

            for (u32 i = 0; i < data.size(); ++i) {
                if (data[i] not_eq kvp.second[i]) {
                    return false;
                }
            }
        }
    }

    // Persistence test: make sure everything comes up ok after a restart
    // following compaction.
    reset();
    Platform pfrm(".regr_output", ".regr_output2");
    initialize({.offset_ = 8});

    if (end_offset not_eq expected_end) {
        std::cerr << "end offset does not match expected!"
                  << " (" << end_offset << ", expected " << expected_end
                  << ")" << std::endl;
        return false;
    }

    if (gap_space not_eq 0) {
        return false;
    }

    for (auto& kvp : files) {
        Vector<char> data;
        read_file_data(kvp.first.c_str(), data);

        if (data.size() not_eq kvp.second.size()) {
            std::cerr << "file size does not match expected!" << std::endl;
            return false;
        }

        for (u32 i = 0; i < data.size(); ++i) {
            if (data[i] not_eq kvp.second[i]) {
                std::cerr << "file mismatched byte!" << std::endl;
                return false;
            }
        }
    }

    return true;
}



bool write_triggered_compaction()
{
    Buffer<std::pair<StringBuffer<68>, Vector<char>>, 64> files;
    u32 expected_end = 0;
    u32 expected_gap = 0;

    Vector<char> test;
    for (int i = 0; i < 1000; ++i) {
        test.push_back('A');
    }

    {
        Platform pfrm(".regr_input", ".regr_output");
        initialize({.offset_ = 8});

        auto stats = statistics();
        std::cout << "bytes remaining " << stats.bytes_available_ << std::endl;

        walk([&files](const char* path, u32) {
            files.emplace_back();
            files.back().first = path;
            read_file_data(path, files.back().second);
        });

        bool compacted = false;
        for (int i = 0; i < 1000 and not compacted; ++i) {
            const auto prev_end = end_offset;
            if (not store_file_data("/stuff.dat", test)) {
                std::cout << "store failed?!" << std::endl;
                return false;
            }
            compacted = end_offset < prev_end;
        }

        if (not compacted) {
            std::cout << "compaction never triggered?!" << std::endl;
            return false;
        }

        // The replaced copy should be the only gap.
        if (end_offset not_eq expected_compacted_end() + gap_space) {
            std::cout << "log not packed after compaction?!" << std::endl;
            return false;
        }

        expected_end = end_offset;
        expected_gap = gap_space;

        for (auto& kvp : files) {
            Vector<char> data;
            read_file_data(kvp.first.c_str(), data);

            if (data.size() not_eq kvp.second.size()) {
                std::cout << "size mismatch?!" << std::endl;
                return false;
            }

            for (u32 i = 0; i < data.size(); ++i) {
                if (data[i] not_eq kvp.second[i]) {
                    std::cout << "byte mismatch?!" << std::endl;
                    return false;
                }
            }
        }
    }

    // Persistence test: make sure everything comes up ok after a restart
    // following compaction.
    reset();
    Platform pfrm(".regr_output", ".regr_output2");
    initialize({.offset_ = 8});

    if (end_offset not_eq expected_end) {
        std::cerr << "end offset does not match expected! (" << end_offset
                  << ", expected " << expected_end << ")" << std::endl;
        return false;
    }

    if (gap_space not_eq expected_gap) {
        std::cout << "gap space bad?! " << gap_space << std::endl;
        return false;
    }

    for (auto& kvp : files) {
        Vector<char> data;
        read_file_data(kvp.first.c_str(), data);

        if (data.size() not_eq kvp.second.size()) {
            return false;
        }

        for (u32 i = 0; i < data.size(); ++i) {
            if (data[i] not_eq kvp.second[i]) {
                return false;
            }
        }
    }

    return true;
}



static bool file_contents_eq(const char* path, Vector<char>& expected)
{
    Vector<char> data;
    read_file_data(path, data);

    if (data.size() not_eq expected.size()) {
        return false;
    }

    for (u32 i = 0; i < data.size(); ++i) {
        if (data[i] not_eq expected[i]) {
            return false;
        }
    }

    return true;
}



// Power loss after each write of an overwrite should leave the old or the new
// contents.
bool overwrite_power_loss()
{
    const char* path = "/save/atomic.dat";

    Vector<char> old_data;
    for (int i = 0; i < 50; ++i) {
        old_data.push_back('o');
    }

    Vector<char> new_data;
    for (int i = 0; i < 150; ++i) {
        new_data.push_back('n');
    }

    int store_writes = 0;
    Vector<char> other_data;
    {
        reset();
        Platform pfrm(".regr_input", ".regr_scratch");
        initialize({.offset_ = 8});
        read_file_data("/mods/init.lisp", other_data);
        store_file_data(path, old_data);
        const int before = Platform::write_count_;
        store_file_data(path, new_data);
        store_writes = Platform::write_count_ - before;
    }

    if (other_data.size() == 0 or store_writes == 0) {
        std::cerr << "test setup failed" << std::endl;
        return false;
    }

    for (int crash_at = 0; crash_at <= store_writes; ++crash_at) {
        {
            reset();
            Platform pfrm(".regr_input", ".regr_crash");
            initialize({.offset_ = 8});
            store_file_data(path, old_data);

            Platform::writes_until_power_loss_ = crash_at;
            try {
                store_file_data(path, new_data);
            } catch (const Platform::PowerLoss&) {
            }
            Platform::writes_until_power_loss_ = -1;
        }

        reset();
        Platform pfrm(".regr_crash", ".regr_crash2");
        initialize({.offset_ = 8});

        const bool has_old = file_contents_eq(path, old_data);
        const bool has_new = file_contents_eq(path, new_data);

        if (not has_old and not has_new) {
            std::cerr << "power loss after " << crash_at << " of "
                      << store_writes << " writes lost the file!" << std::endl;
            return false;
        }

        if (crash_at == store_writes and not has_new) {
            std::cerr << "completed store did not persist new data"
                      << std::endl;
            return false;
        }

        if (not file_contents_eq("/mods/init.lisp", other_data)) {
            std::cerr << "power loss after " << crash_at
                      << " writes corrupted an unrelated file!" << std::endl;
            return false;
        }

        if (file_revisions(path) < 1) {
            return false;
        }

        int valid_copies = 0;
        walk([&](const char* name, u32) {
            if (str_eq(name, path)) {
                ++valid_copies;
            }
        });
        if (valid_copies not_eq 1) {
            std::cerr << "power loss after " << crash_at << " writes left "
                      << valid_copies << " valid copies" << std::endl;
            return false;
        }
    }

    if (Platform::bad_writes_) {
        std::cerr << "detected writes to non-erased flash" << std::endl;
        return false;
    }

    return true;
}



static Vector<char> filled(int count, char c)
{
    Vector<char> result;
    for (int i = 0; i < count; ++i) {
        result.push_back(c);
    }
    return result;
}



static bool revision_eq(const char* path, int revision, Vector<char>& expected)
{
    Vector<char> data;
    read_file_revision(path, revision, data);

    if (data.size() not_eq expected.size()) {
        return false;
    }

    for (u32 i = 0; i < data.size(); ++i) {
        if (data[i] not_eq expected[i]) {
            return false;
        }
    }

    return true;
}



bool revisions()
{
    const char* path = "/save/rev.dat";

    auto v1 = filled(10, 'a');
    auto v2 = filled(21, 'b');
    auto v3 = filled(200, 'c');

    {
        reset();
        Platform pfrm(".regr_input", ".regr_rev");
        initialize({.offset_ = 8});

        store_file_data(path, v1);
        store_file_data(path, v2);
        store_file_data(path, v3, {.use_compression_ = true});

        Vector<RevisionInfo> revs;
        walk_revisions(path, [&](const RevisionInfo& r) { revs.push_back(r); });

        if (revs.size() not_eq 3 or revs[0].index_ not_eq 2 or
            revs[1].index_ not_eq 1 or revs[2].index_ not_eq 0 or
            revs[0].live_ or revs[1].live_ or not revs[2].live_ or
            not(revs[0].log_position_ < revs[1].log_position_ and
                revs[1].log_position_ < revs[2].log_position_)) {
            std::cerr << "unexpected revision list" << std::endl;
            return false;
        }

        const u32 compressed_size = revs[2].size_;
        if (compressed_size >= v3.size()) {
            std::cerr << "expected compressed revision" << std::endl;
            return false;
        }

        if (not revision_eq(path, 0, v3) or not revision_eq(path, 1, v2) or
            not revision_eq(path, 2, v1)) {
            std::cerr << "revision contents mismatch" << std::endl;
            return false;
        }

        Vector<char> none;
        if (read_file_revision(path, 3, none) or
            read_file_revision(path, -1, none)) {
            std::cerr << "read nonexistent revision" << std::endl;
            return false;
        }

        if (not restore_file_revision(path, 2) or
            not file_contents_eq(path, v1) or file_revisions(path) not_eq 4 or
            not revision_eq(path, 1, v3)) {
            std::cerr << "restore failed" << std::endl;
            return false;
        }

        if (not restore_file_revision(path, 1) or
            not file_contents_eq(path, v3)) {
            std::cerr << "restore of compressed revision failed" << std::endl;
            return false;
        }
        bool size_ok = false;
        walk_revisions(path, [&](const RevisionInfo& r) {
            if (r.index_ == 0) {
                size_ok = r.size_ == compressed_size;
            }
        });
        if (not size_ok) {
            std::cerr << "restored revision lost compression" << std::endl;
            return false;
        }
    }

    reset();
    Platform pfrm(".regr_rev", ".regr_rev2");
    initialize({.offset_ = 8});

    if (not file_contents_eq(path, v3) or file_revisions(path) not_eq 5 or
        not revision_eq(path, 1, v1) or not revision_eq(path, 3, v2) or
        not revision_eq(path, 4, v1)) {
        std::cerr << "revisions did not persist" << std::endl;
        return false;
    }

    return Platform::bad_writes_ == 0;
}



bool undelete()
{
    const char* path = "/save/gone.dat";

    auto v1 = filled(30, 'x');
    auto v2 = filled(40, 'y');

    reset();
    Platform pfrm(".regr_input", ".regr_undelete");
    initialize({.offset_ = 8});

    store_file_data(path, v1);
    store_file_data(path, v2);
    unlink_file(path);

    if (file_exists(path)) {
        return false;
    }

    int reported = 0;
    bool reported_live_file = false;
    walk_deleted([&](const char* name, u32) {
        if (str_eq(name, path)) {
            ++reported;
        }
        reported_live_file = reported_live_file or file_exists(name);
    });

    if (reported not_eq 1 or reported_live_file) {
        std::cerr << "walk_deleted reported " << reported << " copies"
                  << (reported_live_file ? ", and a live file" : "")
                  << std::endl;
        return false;
    }

    if (not restore_file_revision(path, 0) or not file_contents_eq(path, v2)) {
        std::cerr << "undelete failed" << std::endl;
        return false;
    }

    bool still_reported = false;
    walk_deleted([&](const char* name, u32) {
        still_reported = still_reported or str_eq(name, path);
    });

    return not still_reported and Platform::bad_writes_ == 0;
}



bool revision_paths()
{
    auto rp = parse_revision_path("/save/a.lisp;-12");
    if (not rp or not str_eq(rp->path_.c_str(), "/save/a.lisp") or
        rp->revision_ not_eq 12) {
        return false;
    }

    rp = parse_revision_path("/save/a.lisp;0");
    if (not rp or rp->revision_ not_eq 0) {
        return false;
    }

    for (auto bad : {"/save/a.lisp", "/save/a.lisp;", "/save/a.lisp;-",
                     "/save/a.lisp;3", "/save/a.lisp;-1x", ";-1"}) {
        if (parse_revision_path(bad)) {
            std::cerr << "parsed " << bad << std::endl;
            return false;
        }
    }

    reset();
    Platform pfrm(".regr_input", ".regr_revpath");
    initialize({.offset_ = 8});

    auto v1 = filled(12, 'p');
    auto v2 = filled(14, 'q');
    store_file_data("/save/rp.dat", v1);
    store_file_data("/save/rp.dat", v2);

    if (not file_contents_eq("/save/rp.dat;-1", v1) or
        not file_contents_eq("/save/rp.dat;0", v2) or
        not file_exists("/save/rp.dat;-1") or
        file_exists("/save/rp.dat;-2")) {
        std::cerr << "revision path reads failed" << std::endl;
        return false;
    }

    if (store_file_data("/save/rp.dat;-1", v1) or
        store_file_data("/save/x;y.dat", v1)) {
        std::cerr << "stored a path containing ';'" << std::endl;
        return false;
    }

    return file_revisions("/save/rp.dat") == 2;
}



bool retained_revisions_test()
{
    const char* path = "/save/kept.dat";
    const char* gone = "/save/kept_gone.dat";

    Vector<char> versions[5] = {filled(20, 'a'),
                                filled(21, 'b'),
                                filled(22, 'c'),
                                filled(23, 'd'),
                                filled(24, 'e')};

    Platform::save_media_wears_ = false;

    {
        reset();
        Platform pfrm(".regr_input", ".regr_kept");
        initialize({.offset_ = 8});

        for (auto& v : versions) {
            store_file_data(path, v);
        }
        store_file_data(gone, versions[0]);
        store_file_data(gone, versions[1]);
        unlink_file(gone);

        compact();

        if (file_revisions(path) not_eq 4 or
            not file_contents_eq(path, versions[4]) or
            not revision_eq(path, 1, versions[3]) or
            not revision_eq(path, 2, versions[2]) or
            not revision_eq(path, 3, versions[1])) {
            std::cerr << "revisions not retained" << std::endl;
            return false;
        }

        if (file_revisions(gone) not_eq 2 or
            not revision_eq(gone, 0, versions[1])) {
            std::cerr << "deleted file not retained" << std::endl;
            return false;
        }

        if (end_offset not_eq expected_compacted_end() + gap_space or
            gap_space == 0) {
            std::cerr << "bad gap accounting" << std::endl;
            return false;
        }

        // Writes past the retention budget must still find space.
        auto big = filled(1000, 'z');
        bool compacted = false;
        for (int i = 0; i < 1000 and not compacted; ++i) {
            auto prev_end = end_offset;
            if (not store_file_data("/save/big.dat", big)) {
                std::cerr << "store failed" << std::endl;
                return false;
            }
            compacted = end_offset < prev_end;
        }

        // The store after compaction leaves one more dead copy of big.dat.
        int free = (int)disk_capacity - (int)expected_compacted_end();
        if (not compacted or (int)gap_space > free / 2 + 1100) {
            std::cerr << "retention exceeded budget" << std::endl;
            return false;
        }
    }

    reset();
    Platform pfrm(".regr_kept", ".regr_kept2");
    initialize({.offset_ = 8});

    Platform::save_media_wears_ = true;

    if (file_revisions(path) < 2 or not file_contents_eq(path, versions[4])) {
        std::cerr << "retained revisions did not persist" << std::endl;
        return false;
    }

    return Platform::bad_writes_ == 0;
}



// Set FUZZ_BASE to run the fuzz tests with a different set of seeds.
static u32 fuzz_base()
{
    auto base = getenv("FUZZ_BASE");
    return base ? atoi(base) : 0;
}



struct Rng
{
    u32 state_;

    u32 next()
    {
        state_ ^= state_ << 13;
        state_ ^= state_ >> 17;
        state_ ^= state_ << 5;
        return state_;
    }

    u32 below(u32 n)
    {
        return next() % n;
    }
};



using Bytes = std::vector<char>;
using Model = std::map<std::string, Bytes>;



static Bytes random_content(Rng& rng)
{
    u32 size;
    auto k = rng.below(100);
    if (k < 5) {
        size = 0;
    } else if (k < 70) {
        size = rng.below(300);
    } else if (k < 95) {
        size = rng.below(3000);
    } else {
        size = rng.below(20000);
    }

    Bytes result;
    auto mode = rng.below(3);
    for (u32 i = 0; i < size; ++i) {
        switch (mode) {
        case 0:
            result.push_back((char)rng.next());
            break;
        case 1:
            result.push_back('a' + rng.below(3));
            break;
        default:
            result.push_back(" (defn foo)\n"[rng.below(12)]);
            break;
        }
    }
    return result;
}



static Vector<char> to_vector(const Bytes& b)
{
    Vector<char> result;
    for (char c : b) {
        result.push_back(c);
    }
    return result;
}



static Bytes to_bytes(Vector<char>& v)
{
    Bytes result;
    for (char c : v) {
        result.push_back(c);
    }
    return result;
}



static Bytes read_bytes_of(const char* path)
{
    Vector<char> data;
    read_file_data(path, data);
    return to_bytes(data);
}



static Bytes read_revision_of(const char* path, int revision)
{
    Vector<char> data;
    read_file_revision(path, revision, data);
    return to_bytes(data);
}



static const char* fuzz_paths[] = {
    "/a.dat",
    "/b",
    "/save/adventure.dat",
    "/save/adventure.lisp",
    "/mods/init.lisp",
    "/x/y/z/deep.txt",
    "/odd.txt",
    "/save/qr.dat",
    // FS_MAX_PATH characters:
    "/long/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
    "aaaaaaaaaaaaa",
};

static constexpr int fuzz_path_count = sizeof fuzz_paths / sizeof fuzz_paths[0];



static void make_blank_image(const char* suffix, int capacity)
{
    std::ofstream out(std::string("Skyland") + suffix,
                      std::ios::out | std::ios::binary);
    for (int i = 0; i < capacity; ++i) {
        out.put((char)0xff);
    }
}



// Owns the emulated save media, and simulates turning the console off and on.
struct Console
{
    std::unique_ptr<Platform> pfrm_;
    bool flip_ = false;

    Console(const char* image)
    {
        reset();
        pfrm_ = std::make_unique<Platform>(image, ".regr_fz_a");
        initialize({.offset_ = 8});
    }

    void reboot()
    {
        const char* in = flip_ ? ".regr_fz_b" : ".regr_fz_a";
        const char* out = flip_ ? ".regr_fz_a" : ".regr_fz_b";
        flip_ = not flip_;
        pfrm_.reset();
        reset();
        pfrm_ = std::make_unique<Platform>(in, out);
        initialize({.offset_ = 8});
    }
};



static bool fuzz_fail(const char* what, u32 seed, int step, const char* path)
{
    std::cerr << what << " (seed " << seed << ", step " << step << ", "
              << (path ? path : "") << ")" << std::endl;
    return false;
}



// Checks the filesystem against the model. Returns an error description, or
// nullptr.
static const char* fuzz_check(const Model& model, const char** bad_path)
{
    std::set<std::string> listed;
    bool dup = false;
    walk([&](const char* name, u32) {
        dup = dup or not listed.insert(name).second;
    });
    if (dup) {
        return "file listed twice";
    }

    for (auto& name : listed) {
        if (not model.count(name)) {
            *bad_path = fuzz_paths[0];
            for (auto p : fuzz_paths) {
                if (name == p) {
                    *bad_path = p;
                }
            }
            return "unexpected file";
        }
    }

    for (auto& [name, contents] : model) {
        *bad_path = name.c_str();
        if (not listed.count(name)) {
            return "missing file";
        }
        if (not file_exists(name.c_str())) {
            return "file_exists false";
        }
        if (read_bytes_of(name.c_str()) not_eq contents) {
            if (getenv("FUZZ_TRACE")) {
                auto got = read_bytes_of(name.c_str());
                u32 i = 0;
                while (i < got.size() and i < contents.size() and
                       got[i] == contents[i]) {
                    ++i;
                }
                std::cout << "  got " << got.size() << " bytes, expected "
                          << contents.size() << ", first diff at " << i
                          << ", file_size " << file_size(name.c_str())
                          << std::endl;
            }
            return "contents differ";
        }
        if (read_revision_of(name.c_str(), 0) not_eq contents) {
            return "revision 0 differs";
        }
        std::string rp = name + ";0";
        if (read_bytes_of(rp.c_str()) not_eq contents) {
            return "revision path differs";
        }
    }

    for (auto p : fuzz_paths) {
        *bad_path = p;
        if (not model.count(p) and file_exists(p)) {
            return "deleted file exists";
        }
    }

    std::set<std::string> deleted;
    bool sizes_ok = true;
    walk_deleted([&](const char* name, u32 size) {
        deleted.insert(name);
        Record r;
        find_revision(name, 0, r);
        sizes_ok = sizes_ok and r.file_info_.data_length_.get() == size;
    });
    for (auto p : fuzz_paths) {
        *bad_path = p;
        bool expect = not model.count(p) and file_revisions(p) > 0;
        if (expect not_eq (bool)deleted.count(p)) {
            return "walk_deleted mismatch";
        }
    }
    if (not sizes_ok) {
        return "walk_deleted size mismatch";
    }

    *bad_path = nullptr;

    if (end_offset not_eq expected_compacted_end() + gap_space) {
        return "log size accounting";
    }

    auto stats = statistics();
    if (stats.bytes_used_ + stats.bytes_available_ not_eq
        disk_capacity - start_offset) {
        return "statistics don't add up";
    }

    if (Platform::bad_writes_ or Platform::oob_accesses_) {
        return "bad media access";
    }

    return nullptr;
}



static u32 record_space(const char* path, u32 data_size)
{
    u32 path_len = strlen(path);
    return sizeof(Record) + path_len + path_len % 2 + data_size + data_size % 2;
}



static bool fuzz_run(u32 seed, int capacity, bool wears, int steps)
{
    Rng rng{seed};
    Platform::save_media_wears_ = wears;
    make_blank_image(".regr_fz_blank", capacity);
    Console console(".regr_fz_blank");

    Model model;

    for (int step = 0; step < steps; ++step) {
        auto path = fuzz_paths[rng.below(fuzz_path_count)];
        auto other = fuzz_paths[rng.below(fuzz_path_count)];
        auto op = rng.below(100);

        if (getenv("FUZZ_TRACE")) {
            std::cout << "step " << step << " op " << op << " " << path << " "
                      << other << std::endl;
        }

        if (op < 45) {
            auto contents = random_content(rng);
            auto data = to_vector(contents);
            bool compress = rng.below(3) == 0;
            auto avail = statistics().bytes_available_;
            bool stored =
                store_file_data(path, data, {.use_compression_ = compress});
            if (getenv("FUZZ_TRACE")) {
                std::cout << "  store size " << contents.size() << " compress "
                          << compress << " -> " << stored << ", avail "
                          << avail << ", end " << end_offset << ", gap "
                          << gap_space << std::endl;
            }
            if (stored) {
                model[path] = contents;
            } else if (not compress and
                       record_space(path, contents.size()) + 2 * sizeof(Record) <
                           avail) {
                return fuzz_fail("store failed with space", seed, step, path);
            }
        } else if (op < 55) {
            unlink_file(path);
            model.erase(path);
        } else if (op < 62) {
            console.reboot();
        } else if (op < 65) {
            compact();
        } else if (op < 75) {
            int revs = file_revisions(path);
            if (revs) {
                int rev = rng.below(revs);
                auto contents = read_revision_of(path, rev);
                std::string rp = std::string(path) + ";-" + std::to_string(rev);
                if (rev and read_bytes_of(rp.c_str()) not_eq contents) {
                    return fuzz_fail("revision path read", seed, step, path);
                }
                if (restore_file_revision(path, rev)) {
                    model[path] = contents;
                }
            }
        } else if (op < 82) {
            if (copy_file(path, other)) {
                model[other] = model[path];
            }
        } else if (op < 88) {
            if (move_file(path, other)) {
                auto contents = model[path];
                model.erase(path);
                model[other] = contents;
            }
        } else if (op < 94) {
            // Rejected names must not be stored.
            std::string long_path = std::string(fuzz_paths[8]) + "b";
            std::string huge_path(300, 'h');
            huge_path[0] = '/';
            const char* bad[] = {"",
                                 "rel/path",
                                 "/semi;colon",
                                 "/x\x80",
                                 long_path.c_str(),
                                 huge_path.c_str()};
            auto data = to_vector(random_content(rng));
            if (store_file_data(bad[rng.below(6)], data)) {
                return fuzz_fail("stored a bad name", seed, step, nullptr);
            }
        } else {
            auto data = to_vector(Bytes(rng.below(70000), 'q'));
            if (store_file_data(path, data) and data.size() > 65535) {
                return fuzz_fail("stored an oversized file", seed, step, path);
            }
            if (data.size() <= 65535 and file_exists(path) and
                read_bytes_of(path).size() == data.size()) {
                model[path] = to_bytes(data);
            }
        }

        const char* bad_path = nullptr;
        if (auto err = fuzz_check(model, &bad_path)) {
            return fuzz_fail(err, seed, step, bad_path);
        }
    }

    Platform::save_media_wears_ = true;
    return true;
}



bool vector_refill()
{
    // Refilling a vector past a chunk boundary, after clear() or pop_back(),
    // used to write past the end of the first chunk.
    Vector<char> v;
    Vector<char> neighbor;
    for (int i = 0; i < 20000; ++i) {
        v.push_back('x');
        neighbor.push_back((char)i);
    }

    for (int round = 0; round < 3; ++round) {
        if (round == 0) {
            v.clear();
        } else {
            while (v.size() > (u32)(round * 7000)) {
                v.pop_back();
            }
        }
        while (v.size() < 20000) {
            v.push_back((char)(v.size() * 7));
        }
        u32 i = 0;
        for (char c : v) {
            bool refilled = round == 0 or i >= (u32)(round * 7000);
            if (refilled and c not_eq (char)(i * 7)) {
                std::cerr << "refill mismatch at " << i << std::endl;
                return false;
            }
            ++i;
        }
    }

    u32 i = 0;
    for (char c : neighbor) {
        if (c not_eq (char)i++) {
            std::cerr << "neighboring vector corrupted" << std::endl;
            return false;
        }
    }

    return true;
}



bool fuzz_model()
{
    if (auto seed = getenv("FUZZ_SEED")) {
        auto n = atoi(seed);
        return fuzz_run(n,
                        atoi(getenv("FUZZ_CAP")),
                        atoi(getenv("FUZZ_WEARS")),
                        atoi(getenv("FUZZ_STEPS")));
    }

    if (strlen(fuzz_paths[8]) not_eq FS_MAX_PATH) {
        std::cerr << "long test path is the wrong length" << std::endl;
        return false;
    }

    for (u32 seed = 1; seed <= 60; ++seed) {
        if (not fuzz_run(seed * 7919 + fuzz_base(),
                         seed % 2 ? 32000 : 64000,
                         seed % 3,
                         300)) {
            Platform::save_media_wears_ = true;
            return false;
        }
    }
    return true;
}



static Model observe()
{
    Model result;
    std::vector<std::string> names;
    walk([&](const char* name, u32) { names.push_back(name); });
    for (auto& n : names) {
        result[n] = read_bytes_of(n.c_str());
    }
    return result;
}



// Random operations, with power cut at a random point during some of them.
// After a cut, the file being operated on must hold its old or new contents,
// and other files must be intact, unless the cut happened during compaction,
// where files not yet written back are lost.
static bool fuzz_power_run(u32 seed, int capacity, bool wears, int steps)
{
    Rng rng{seed};
    Platform::save_media_wears_ = wears;
    make_blank_image(".regr_fz_blank", capacity);
    Console console(".regr_fz_blank");

    Model model;

    for (int step = 0; step < steps; ++step) {
        auto path = fuzz_paths[rng.below(fuzz_path_count)];
        auto op = rng.below(100);

        const bool had = model.count(path);
        const Bytes old = had ? model[path] : Bytes{};
        Optional<Bytes> updated;

        if (rng.below(3) == 0) {
            Platform::writes_until_power_loss_ =
                rng.below(4) == 0 ? rng.below(4000) : rng.below(12);
        }
        const int erases = Platform::erase_count_;

        if (getenv("FUZZ_TRACE")) {
            std::cout << "step " << step << " op " << op << " " << path
                      << " cut " << Platform::writes_until_power_loss_
                      << " had " << had << " old size " << old.size()
                      << std::endl;
        }

        bool lost_power = false;
        try {
            if (op < 55) {
                auto contents = random_content(rng);
                auto data = to_vector(contents);
                updated = contents;
                if (store_file_data(
                        path, data, {.use_compression_ = rng.below(3) == 0})) {
                    model[path] = contents;
                }
            } else if (op < 70) {
                unlink_file(path);
                model.erase(path);
            } else if (op < 85) {
                int revs = file_revisions(path);
                if (revs) {
                    int rev = rng.below(revs);
                    auto contents = read_revision_of(path, rev);
                    updated = contents;
                    if (restore_file_revision(path, rev)) {
                        model[path] = contents;
                    }
                }
            } else if (op < 92) {
                compact();
            } else {
                Platform::writes_until_power_loss_ = -1;
                console.reboot();
            }
        } catch (Platform::PowerLoss&) {
            lost_power = true;
        }
        Platform::writes_until_power_loss_ = -1;

        if (lost_power) {
            const bool erased = Platform::erase_count_ not_eq erases;

            // Sometimes cut power again, during recovery at boot.
            bool double_fault = false;
            if (rng.below(3) == 0) {
                Platform::writes_until_power_loss_ = rng.below(200);
                try {
                    console.reboot();
                } catch (Platform::PowerLoss&) {
                    double_fault = true;
                }
                Platform::writes_until_power_loss_ = -1;
            }
            console.reboot();
            auto seen = observe();

            for (auto& [name, contents] : seen) {
                if (name == path) {
                    if (getenv("FUZZ_TRACE")) {
                        std::cout << "  after cut: size " << contents.size()
                                  << ", new size "
                                  << (updated ? (int)updated->size() : -1)
                                  << ", erased " << erased << std::endl;
                    }
                    if (not(had and contents == old) and
                        not(updated and contents == *updated)) {
                        return fuzz_fail("cut left torn file", seed, step, path);
                    }
                } else if (not model.count(name) or
                           model[name] not_eq contents) {
                    return fuzz_fail("cut changed another file",
                                     seed,
                                     step,
                                     name.c_str());
                }
            }

            for (auto& [name, contents] : model) {
                bool may_vanish = erased or double_fault or
                                  (name == path and op >= 55 and op < 70);
                if (not seen.count(name) and not may_vanish) {
                    return fuzz_fail("cut lost a file", seed, step, name.c_str());
                }
            }

            model = seen;
        }

        const char* bad_path = nullptr;
        if (auto err = fuzz_check(model, &bad_path)) {
            return fuzz_fail(err, seed, step, bad_path);
        }
    }

    Platform::save_media_wears_ = true;
    return true;
}



bool fuzz_power_loss()
{
    if (auto seed = getenv("FUZZ_POWER_SEED")) {
        return fuzz_power_run(atoi(seed),
                              atoi(getenv("FUZZ_CAP")),
                              atoi(getenv("FUZZ_WEARS")),
                              atoi(getenv("FUZZ_STEPS")));
    }

    for (u32 seed = 1; seed <= 60; ++seed) {
        if (not fuzz_power_run(
                seed * 104729 + fuzz_base(),
                seed % 2 ? 32000 : 64000,
                seed % 3,
                250)) {
            Platform::save_media_wears_ = true;
            return false;
        }
    }
    return true;
}



// Damages a valid image at random, then checks that booting and using the
// filesystem neither crashes nor touches memory outside of the save media, and
// that the filesystem works normally afterwards.
static bool fuzz_corrupt_run(u32 seed)
{
    Rng rng{seed};
    Platform::save_media_wears_ = rng.below(2);
    make_blank_image(".regr_fz_blank", rng.below(2) ? 32000 : 64000);
    Console console(".regr_fz_blank");

    for (int i = 0; i < 40; ++i) {
        auto path = fuzz_paths[rng.below(fuzz_path_count)];
        if (rng.below(5) == 0) {
            unlink_file(path);
        } else {
            auto data = to_vector(random_content(rng));
            store_file_data(path, data, {.use_compression_ = rng.below(2) == 1});
        }
    }

    auto& media = console.pfrm_->data_;
    const u32 limit = std::min<u32>(end_offset + 64, media.size());
    for (int i = 0, n = 1 + rng.below(4); i < n; ++i) {
        u32 off = 8 + rng.below(limit - 8);
        switch (rng.below(3)) {
        case 0:
            media[off] ^= 1 << rng.below(8);
            break;
        case 1:
            media[off] = rng.next();
            break;
        default:
            media[off] = rng.below(2) ? 0xff : 0x00;
            break;
        }
    }

    console.reboot();

    std::vector<std::string> names;
    walk([&](const char* name, u32) { names.push_back(name); });
    for (auto& n : names) {
        read_bytes_of(n.c_str());
        walk_revisions(n.c_str(), [](const RevisionInfo&) {});
        read_revision_of(n.c_str(), 1);
    }
    walk_deleted([](const char* name, u32) { read_revision_of(name, 0); });

    auto after = random_content(rng);
    auto data = to_vector(after);
    bool stored = store_file_data("/after.dat", data);
    if (stored and read_bytes_of("/after.dat") not_eq after) {
        return fuzz_fail("bad read after corruption", seed, 0, "/after.dat");
    }
    compact();
    console.reboot();
    if (stored and read_bytes_of("/after.dat") not_eq after) {
        return fuzz_fail("bad read after reboot", seed, 0, "/after.dat");
    }

    if (end_offset not_eq expected_compacted_end() + gap_space) {
        return fuzz_fail("log size accounting", seed, 0, nullptr);
    }

    if (Platform::bad_writes_ or Platform::oob_accesses_) {
        return fuzz_fail("bad media access", seed, 0, nullptr);
    }

    Platform::save_media_wears_ = true;
    return true;
}



bool fuzz_corruption()
{
    for (u32 seed = 1; seed <= 400; ++seed) {
        if (not fuzz_corrupt_run(seed * 6151 + fuzz_base())) {
            Platform::save_media_wears_ = true;
            return false;
        }
    }
    return true;
}



static bool edge_fail(const char* what)
{
    std::cerr << what << std::endl;
    return false;
}



bool edge_cases()
{
    const char* long_path = fuzz_paths[8];

    {
        make_blank_image(".regr_edge", 32000);
        Console console(".regr_edge");

        // Empty files.
        Vector<char> empty;
        if (not store_file_data("/empty", empty) or not file_exists("/empty") or
            read_bytes_of("/empty").size() not_eq 0) {
            return edge_fail("empty file");
        }
        if (not copy_file("/empty", "/empty2") or not file_exists("/empty2")) {
            return edge_fail("copy of empty file");
        }
        console.reboot();
        compact();
        if (not file_exists("/empty") or not file_exists("/empty2")) {
            return edge_fail("empty file lost");
        }

        // Revision paths that must not resolve.
        auto data = to_vector(Bytes(100, 'L'));
        store_file_data(long_path, data);
        std::string past_max = std::string(long_path) + "XYZ;0";
        const char* bad[] = {"/empty;",
                             ";0",
                             "/empty;-",
                             "/empty;1",
                             "/empty;-x",
                             "/empty;-99999999999999999999",
                             past_max.c_str()};
        for (auto p : bad) {
            if (read_bytes_of(p).size() or file_exists(p)) {
                std::cerr << p << ": ";
                return edge_fail("bad revision path resolved");
            }
        }

        // Harmless no-ops.
        unlink_file("/nonexistent");
        unlink_file("/");
        unlink_file("");
        if (file_exists("") or file_exists("/")) {
            return edge_fail("empty path exists");
        }
    }

    {
        // Fill the media, then make sure that failed stores change nothing.
        Platform::save_media_wears_ = true;
        make_blank_image(".regr_edge", 32000);
        Console console(".regr_edge");

        Model model;
        for (int i = 0;; ++i) {
            std::string path = "/fill/" + std::to_string(i);
            Bytes contents(1000, 'a' + i % 26);
            auto data = to_vector(contents);
            if (not store_file_data(path.c_str(), data)) {
                break;
            }
            model[path] = contents;
        }

        auto first = model.begin()->first;
        auto big = to_vector(Bytes(5000, 'Z'));
        if (store_file_data(first.c_str(), big)) {
            return edge_fail("overwrite fit in a full filesystem?");
        }

        const char* bad_path = nullptr;
        if (auto err = fuzz_check(model, &bad_path)) {
            return edge_fail(err);
        }
        console.reboot();
        if (auto err = fuzz_check(model, &bad_path)) {
            return edge_fail(err);
        }

        for (auto& [name, contents] : model) {
            unlink_file(name.c_str());
        }
        compact();
        if (end_offset not_eq log_begin()) {
            return edge_fail("space not reclaimed");
        }
    }

    {
        // Files too large for the record's 16 bit length field.
        make_blank_image(".regr_edge", 140000);
        Console console(".regr_edge");
        auto contents = Bytes(70000, 'k');
        auto data = to_vector(contents);
        if (store_file_data("/huge", data) and
            read_bytes_of("/huge") not_eq contents) {
            return edge_fail("oversized file stored incorrectly");
        }
    }

    {
        // A record that ends exactly at the end of the save media. Valid as
        // far as initialize() is concerned, but leaves no room after it.
        make_blank_image(".regr_edge", 32000);
        {
            Console console(".regr_edge");
            auto& media = console.pfrm_->data_;
            const u32 at = log_begin();
            const u16 length = media.size() - at - sizeof(Record) - 2;
            u8 crc8 = 0;
            for (u32 i = 0; i < length; ++i) {
                media[at + sizeof(Record) + 2 + i] = 0;
                crc8 = crc8_table[0 ^ crc8];
            }
            media[at + 2] = crc8;
            media[at + 3] = 0;
            media[at + 4] = 0;
            media[at + 5] = 2;
            media[at + 6] = length & 0xff;
            media[at + 7] = length >> 8;
            media[at + 8] = '/';
            media[at + 9] = 'f';
            console.reboot();

            auto small = to_vector(Bytes(10, 's'));
            store_file_data("/g", small);
            if (Platform::bad_writes_ or Platform::oob_accesses_) {
                return edge_fail("store past the end of the save media");
            }
        }
    }

    {
        // An empty file whose padding flag got set.
        make_blank_image(".regr_edge", 32000);
        Console console(".regr_edge");
        Vector<char> empty;
        store_file_data("/e", empty);
        console.pfrm_->data_[log_begin() + 3] |=
            Record::FileInfo::Flags0::has_end_padding;
        console.reboot();

        Vector<char> out;
        read_file_data("/e", out);
        if (out.size() not_eq 0) {
            return edge_fail("padded empty record read wrong");
        }
        walk([](const char* name, u32) {
            Vector<char> v;
            read_file_data(name, v);
        });
    }

    return Platform::bad_writes_ == 0 and Platform::oob_accesses_ == 0;
}



using Snapshot = std::map<std::string, std::vector<char>>;

static Snapshot snapshot()
{
    Snapshot result;
    Vector<StringBuffer<FS_MAX_PATH>> names;
    walk([&](const char* name, u32) { names.push_back(name); });
    for (auto& name : names) {
        Vector<char> data;
        read_file_data(name.c_str(), data);
        auto& out = result[name.c_str()];
        for (char c : data) {
            out.push_back(c);
        }
    }
    return result;
}



bool compaction_power_loss()
{
    for (bool wears : {true, false}) {
        Platform::save_media_wears_ = wears;

        Snapshot before;
        {
            reset();
            Platform pfrm(".regr_input", ".regr_cbase");
            initialize({.offset_ = 8});
            for (int i = 0; i < 6; ++i) {
                StringBuffer<32> path("/cut/");
                path += stringify(i);
                auto v1 = filled(30 + i * 7, 'a' + i);
                auto v2 = filled(50 + i * 3, 'A' + i);
                store_file_data(path.c_str(), v1);
                store_file_data(path.c_str(), v2);
            }
            before = snapshot();
        }

        u32 prev_count = 0;
        for (int cut = 0;; ++cut) {
            bool lost_power = false;
            {
                reset();
                Platform pfrm(".regr_cbase", ".regr_ccut");
                initialize({.offset_ = 8});
                Platform::writes_until_power_loss_ = cut;
                try {
                    compact();
                } catch (Platform::PowerLoss&) {
                    lost_power = true;
                }
                Platform::writes_until_power_loss_ = -1;
            }

            reset();
            Platform pfrm(".regr_ccut", ".regr_ccut2");
            initialize({.offset_ = 8});
            auto after = snapshot();

            for (auto& [name, contents] : after) {
                auto found = before.find(name);
                if (found == before.end() or found->second not_eq contents) {
                    std::cerr << "corrupt file " << name << " after cut "
                              << cut << std::endl;
                    return false;
                }
            }

            if (after.size() < prev_count) {
                std::cerr << "files lost by a later cut " << cut << std::endl;
                return false;
            }

            if (not lost_power) {
                // At most the record being written at the cut is lost.
                if (after.size() not_eq before.size() or
                    prev_count + 1 < before.size()) {
                    std::cerr << "files missing after compaction" << std::endl;
                    return false;
                }
                break;
            }
            prev_count = after.size();
        }
    }

    Platform::save_media_wears_ = true;

    return Platform::bad_writes_ == 0;
}



void regression()
{
    int pass_count = 0;
    int fail_count = 0;

    std::cout << "starting fs regression...\n" << std::endl;

    if (getenv("FUZZ_POWER_SEED")) {
        fuzz_power_loss();
        return;
    }

    if (getenv("EDGE_ONLY")) {
        puts(edge_cases() ? "[passed]" : "[failed]");
        return;
    }

#define TEST_CASE(PROC)                                                        \
    reset();                                                                   \
    std::cout << "running: " #PROC "... \n";                                   \
    if (not PROC()) {                                                          \
        puts("[failed]");                                                      \
        ++fail_count;                                                          \
    } else {                                                                   \
        puts("[passed]");                                                      \
        ++pass_count;                                                          \
    }                                                                          \
    puts("");

    TEST_CASE(basic_readwrite);
    TEST_CASE(persistence);
    TEST_CASE(compaction);
    TEST_CASE(write_triggered_compaction);
    TEST_CASE(overwrite_power_loss);
    TEST_CASE(revisions);
    TEST_CASE(undelete);
    TEST_CASE(revision_paths);
    TEST_CASE(retained_revisions_test);
    TEST_CASE(compaction_power_loss);
    TEST_CASE(vector_refill);
    TEST_CASE(edge_cases);
    TEST_CASE(fuzz_model);
    TEST_CASE(fuzz_power_loss);
    TEST_CASE(fuzz_corruption);

    puts("");
    std::cout << pass_count << " tests passed" << std::endl;
    std::cout << fail_count << " tests failed" << std::endl;
}



} // namespace flash_filesystem


bool is_name_bad(const char* name)
{
    while (*name not_eq '\0') {
        if (*name < 0 or *name > 127) {
            return true;
        }
        ++name;
    }

    return false;
}


int main()
{
    flash_filesystem::regression();

    return 0;

    Platform pfrm(".logstructured.sav", ".logstructured.edit.sav");

    flash_filesystem::initialize({.offset_ = 8});

    std::cout << "initial walk: " << std::endl;
    flash_filesystem::walk(
        [](const char* name, u32) { std::cout << name << std::endl; });


    std::cout << "used: " << flash_filesystem::sector_used() << std::endl;
    std::cout << "avail: " << flash_filesystem::sector_avail() << std::endl;

    Vector<char> test_data;
    flash_filesystem::read_file_data("/mods/init.lisp", test_data);
    std::string str;
    for (char c : test_data) {
        str.push_back(c);
    }
    std::cout << "got file: \n" << str << std::endl;


    puts("test...");
    Vector<char> test;
    for (int i = 0; i < 999; ++i) {
        test.push_back('a');
    }

    flash_filesystem::store_file_data("/test.dat", test);
    flash_filesystem::store_file_data("/mods/init.lisp", test);

    puts("");

    flash_filesystem::walk(
        [](const char* name, u32) { std::cout << name << std::endl; });

    std::cout << "used: " << flash_filesystem::sector_used() << std::endl;
    std::cout << "avail: " << flash_filesystem::sector_avail() << std::endl;
    std::cout << "gap: " << flash_filesystem::gap_space << std::endl;



    puts("compact!");
    flash_filesystem::compact();
    puts("");

    flash_filesystem::walk(
        [](const char* name, u32) { std::cout << name << std::endl; });

    std::cout << "used: " << flash_filesystem::sector_used() << std::endl;
    std::cout << "avail: " << flash_filesystem::sector_avail() << std::endl;
    std::cout << "gap: " << flash_filesystem::gap_space << std::endl;

    flash_filesystem::unlink_file("/mods/init.lisp");

    test.clear();
    flash_filesystem::read_file_data("/save/macro.dat", test);
    std::cout << test.size() << std::endl;

    puts("stress test: write a large object repeatedly to trigger compaction:");
    flash_filesystem::store_file_data("/save/macro.dat", test);
    flash_filesystem::store_file_data("/save/macro.dat", test);
    flash_filesystem::store_file_data("/save/macro.dat", test);
    flash_filesystem::store_file_data("/save/macro.dat", test);
    flash_filesystem::store_file_data("/save/macro.dat", test);
    flash_filesystem::store_file_data("/save/macro.dat", test);
    flash_filesystem::store_file_data("/save/macro.dat", test);
    flash_filesystem::store_file_data("/save/macro.dat", test);
    flash_filesystem::store_file_data("/save/macro.dat", test);
    flash_filesystem::store_file_data("/save/macro.dat", test);
    flash_filesystem::store_file_data("/save/macro.dat", test);
    flash_filesystem::store_file_data("/save/macro.dat", test);
    flash_filesystem::store_file_data("/save/macro.dat", test);

    flash_filesystem::walk(
        [](const char* name, u32) { std::cout << name << std::endl; });
}
#endif // __TEST__
