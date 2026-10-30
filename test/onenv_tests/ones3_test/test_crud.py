"""Authors: Bartek Kryza
Copyright (C) 2021 onedata.org
This software is released under the MIT license cited in 'LICENSE.txt'
"""

import hashlib
import pytest
import time
from concurrent.futures import ThreadPoolExecutor, wait, ALL_COMPLETED

import requests

from .common import *
from .conftest import create_s3client, get_user_token_with_path_caveat
from .big_list_of_naughty_strings import big_list_of_naughty_strings


def test_put_object_simple(s3_client, bucket):
    key = random_path()

    body = random_bytes()
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_client.get_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')
    assert (res['Body'].read() == body)


def test_put_object_simple_https(s3_https_client, bucket_https):
    key = random_path()

    body = random_bytes()
    etag = hashlib.md5(body).hexdigest()

    s3_https_client.put_object(Bucket=bucket_https, Key=key, Body=body)
    res = s3_https_client.get_object(Bucket=bucket_https, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')
    assert (res['Body'].read() == body)


def test_get_object_readonly_token(s3_client, s3_readonly_client, bucket):
    key = random_path()

    body = random_bytes()
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_readonly_client.get_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')
    assert (res['Body'].read() == body)


def test_put_object_naughty_file_names(s3_client, bucket, thread_count=25):
    def put_get_object(job):
        bucket_, key_, body_ = job
        etag_ = hashlib.md5(body_).hexdigest()
        s3_client.put_object(Bucket=bucket_, Key=key_, Body=body_)
        res = s3_client.get_object(Bucket=bucket_, Key=key_)
        assert (res['ContentLength'] == len(body_))
        assert (res['ETag'] == f'"{etag_}"')

    with ThreadPoolExecutor(thread_count) as pool:
        jobs = [(bucket, f'{random_str()}/{name}', random_bytes(4)) \
                for name in big_list_of_naughty_strings]
        futures = [pool.submit(put_get_object, job) for job in jobs]
        wait(futures, timeout=30, return_when=ALL_COMPLETED)


def test_put_object_1B(s3_client, bucket):
    key = random_path()

    body = b'x'
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_client.get_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')
    assert (res['Body'].read() == body)


def test_put_object_2B(s3_client, bucket):
    key = random_path()

    body = b'xy'
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_client.get_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')
    assert (res['Body'].read() == body)


def test_multisession_put_object_2B(s3_clients, bucket):
    for s3client in s3_clients:
        test_put_object_2B(s3client, bucket)


def test_put_object_1MB(s3_client, bucket):
    key = random_path()

    body = b'x' * 1024 * 1024
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_client.get_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')
    assert (res['Body'].read() == body)


def test_put_object_4MB(s3_client, bucket):
    key = random_path()

    body = b'x' * 1024 * 1024 * 4
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_client.get_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')
    assert (res['Body'].read() == body)


def test_put_object_10MB(s3_client, bucket):
    key = random_path()

    body = b'x' * 1024 * 1024 * 10
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_client.get_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')
    assert (res['Body'].read() == body)


def test_put_object_overwrite(s3_client, bucket):
    key = random_path()

    body = random_bytes()
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_client.get_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')

    body = random_bytes()
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_client.get_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')


@pytest.mark.parametrize(
    "prefix",
    [
        pytest.param('dir1/'), pytest.param('dir1/dir2/dir3/dir4/')
    ],
)
def test_put_object_with_prefix(s3_client, bucket, prefix):
    key = prefix + random_str()

    body = random_bytes()
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_client.get_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')


@pytest.mark.parametrize(
    "prefix_list,count",
    [
        pytest.param(
            ['dir1/', 'dir1/dir2/', 'dir1/dir2/', 'dir2/dir3/dir4/dir5/'], 10),
        pytest.param(['dir50/'], 50)
    ],
)
def test_put_and_get_objects(s3_client, bucket, prefix_list, count):
    keys = {}

    for prefix in prefix_list:
        for i in range(count):
            body = random_bytes()
            etag = hashlib.md5(body).hexdigest()
            key = f'{prefix}file-{i}.txt'

            s3_client.put_object(Bucket=bucket, Key=key, Body=body)

            keys[key] = {'body': body, 'etag': etag}

    for key in keys.keys():
        res = s3_client.get_object(Bucket=bucket, Key=key)
        assert (res['ContentLength'] == len(keys[key]['body']))
        assert (res['ETag'] == f'"{keys[key]["etag"]}"')


@pytest.mark.parametrize(
    "prefix_list,count",
    [
        pytest.param(
            ['dir1/', 'dir1/dir2/', 'dir1/dir2/', 'dir2/dir3/dir4/dir5/'], 250),
        pytest.param(['dir50/'], 1250)
    ],
)
def test_put_objects_large(bucket, s3_client, prefix_list, count,
                           thread_count=100):
    keys = []

    def put_object(job):
        bucket_, key_, body_, etag_ = job
        res = s3_client.put_object(Bucket=bucket_, Key=key_, Body=body_)
        assert (res['ContentLength'] == len(body_))
        assert (res['ETag'] == f'"{etag_}"')

    for prefix in prefix_list:
        for i in range(count):
            body = random_bytes()
            etag = hashlib.md5(body).hexdigest()
            key = f'{prefix}file-{i}.txt'
            keys.append((bucket, key, body, etag))

    with ThreadPoolExecutor(thread_count) as pool:
        jobs = keys
        futures = [pool.submit(put_object, job) for job in jobs]
        wait(futures, timeout=30, return_when=ALL_COMPLETED)


def test_put_same_object_in_path_multiple(s3_client, uuid_str, bucket):
    name = f'dir1/dir2/dir3/dir4/dir5/dir6/dir7/dir8/dir9/{uuid_str}'
    thread_count = 25
    file_count = 100

    def task(args):
        key = args[0]

        body = random_bytes(10)
        etag = hashlib.md5(body).hexdigest()

        s3_client.put_object(Bucket=bucket, Key=key, Body=body)

    executor = ThreadPoolExecutor(thread_count)
    futs = []
    for i in range(0, file_count):
        futs.append(executor.submit(task, (name,)))

    wait(futs)

    failed = 0

    for f in futs:
        if f.exception():
            print(f.exception())
            failed += 1

    assert (failed == 0)


def test_delete_object(s3_client, bucket):
    key = random_path()

    body = random_bytes()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)

    s3_client.get_object(Bucket=bucket, Key=key)

    s3_client.delete_object(Bucket=bucket, Key=key)

    with pytest.raises(s3_client.exceptions.ClientError) as excinfo:
        s3_client.get_object(Bucket=bucket, Key=key)

    assert 'Not Found' in str(excinfo.value)


def test_delete_objects(s3_client, bucket):
    body = random_bytes()

    files = [f'f-{i}.txt' for i in range(10)]

    for f in files:
        s3_client.put_object(Bucket=bucket, Key=f, Body=body)

    res = s3_client.list_objects_v2(Bucket=bucket, Delimiter='/',
                                    EncodingType='path', MaxKeys=1000,
                                    Prefix='')

    assert (res['KeyCount'] == 10)

    s3_client.delete_objects(Bucket=bucket,
                             Delete={'Objects': [{'Key': f} for f in files]})

    res = s3_client.list_objects_v2(Bucket=bucket, Delimiter='/',
                                    EncodingType='path', MaxKeys=1000,
                                    Prefix='')

    assert (res['KeyCount'] == 0)


def test_get_object_range(s3_client, bucket):
    key = random_path()

    body = random_bytes(10)
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_client.get_object(Bucket=bucket, Key=key, Range="bytes=2-4")

    assert (res['ContentLength'] == 3)
    assert (res['ContentRange'] == 'bytes 2-4/10')
    assert (res['ResponseMetadata']['HTTPStatusCode'] == 206)
    assert (res['ResponseMetadata']['HTTPHeaders']['content-range']
            == 'bytes 2-4/10')
    assert (res['ETag'] == f'"{etag}"')
    assert (res['Body'].read() == body[2:5])


@pytest.mark.parametrize(
    "size",
    [
        pytest.param(1024), pytest.param(5 * 1024 * 1024)
    ],
)
def test_get_object_remote(s3_client, oneprovider_2_ip, onezone_admin_token,
                           size):
    class FileLocationNotYetReplicated(Exception):
        "Raised when file location is not yet replicated between providers"
        pass

    bucket = 'test_get_object_remote'
    key = random_str()

    data = random_bytes(size)

    retries = 5
    success = False
    while retries > 0 and not success:
        try:
            r = put_file(oneprovider_2_ip, onezone_admin_token, bucket, key,
                         data)

            if r.status_code != 201:
                raise FileLocationNotYetReplicated

            success = True
        except Exception as e:
            # Wait for the file to show up at oneprovider 1
            time.sleep(2)
        finally:
            retries = retries - 1

    retries = 10
    success = False
    while retries > 0 and not success:
        try:
            res = s3_client.get_object(Bucket=bucket, Key=key)

            if res['ContentLength'] < len(data):
                raise FileLocationNotYetReplicated

            assert (res['ContentLength'] == len(data))
            assert (res['Body'].read() == data)

            success = True
        except (
        s3_client.exceptions.ClientError, FileLocationNotYetReplicated) as e:
            # Wait for the file to show up at oneprovider 1
            time.sleep(2)
        finally:
            retries = retries - 1

    assert (success)


@pytest.mark.parametrize(
    "size",
    [
        pytest.param(1024), pytest.param(5 * 1024 * 1024)
    ],
)
def test_get_object_remote_readonly_token(s3_client, s3_readonly_client,
                                          oneprovider_2_ip, onezone_admin_token,
                                          size):
    bucket = 'test_get_object_remote'
    key = random_str()

    data = random_bytes(size)

    r = put_file(oneprovider_2_ip, onezone_admin_token, bucket, key, data)

    assert (r.status_code == 201)

    retries = 10
    while retries > 0:
        try:
            res = s3_readonly_client.get_object(Bucket=bucket, Key=key)

            assert (res['ContentLength'] == len(data))
            assert (res['Body'].read() == data)

            break
        except s3_client.exceptions.ClientError as e:
            # Wait for the file to show up at oneprovider 1
            time.sleep(2)
        finally:
            retries = retries - 1

    assert (retries > 0)


@pytest.mark.parametrize(
    "size",
    [
        pytest.param(1024), pytest.param(5 * 1024 * 1024)
    ],
)
def test_get_object_remote_oneclient_interface_token(s3_client, s3_oneclient_interface_client,
                                          oneprovider_2_ip, onezone_admin_token,
                                          size):
    bucket = 'test_get_object_remote'
    key = random_str()

    data = random_bytes(size)

    r = put_file(oneprovider_2_ip, onezone_admin_token, bucket, key, data)

    assert (r.status_code == 201)

    retries = 10
    while retries > 0:
        try:
            res = s3_oneclient_interface_client.get_object(Bucket=bucket, Key=key)

            assert (res['ContentLength'] == len(data))
            assert (res['Body'].read() == data)

            break
        except s3_client.exceptions.ClientError as e:
            # Wait for the file to show up at oneprovider 1
            time.sleep(2)
        finally:
            retries = retries - 1

    assert (retries > 0)


def test_get_object_range_multiple(s3_client, bucket, uuid_str):
    name = uuid_str
    thread_count = 100
    file_count = 500

    def generate_body():
        body = random_bytes(10)
        etag = hashlib.md5(body).hexdigest()

        return (body, etag)

    def task(name, body, etag):
        key = f'dir0/dir1/dir2/dir3/dir4/dir5/dir6/dir7/dir8/dir9/{random_str()}'

        s3_client.put_object(Bucket=bucket, Key=key, Body=body)
        res = s3_client.get_object(Bucket=bucket, Key=key, Range="bytes=2-4")

        assert (res['ContentLength'] == 3)
        assert (res['ContentRange'] == 'bytes 2-4/10')
        assert (res['ResponseMetadata']['HTTPStatusCode'] == 206)
        assert (res['ResponseMetadata']['HTTPHeaders']['content-range']
                == 'bytes 2-4/10')
        assert (res['ETag'] == f'"{etag}"')
        assert (res['Body'].read() == body[2:5])

        s3_client.delete_object(Bucket=bucket, Key=key)

    executor = ThreadPoolExecutor(thread_count)
    futs = []
    for i in range(0, file_count):
        body, etag = generate_body()
        futs.append(executor.submit(task, name, body, etag))

    wait(futs)

    failed = 0

    for f in futs:
        if f.exception():
            print(f.exception())
            failed += 1

    assert (failed == 0)


def test_multisession_get_object_range_multiple(s3_clients, bucket):
    for s3client in s3_clients:
        uuid_str = random_str()
        test_get_object_range_multiple(s3client, bucket, uuid_str)


def test_head_object(s3_client, bucket):
    key = random_path()

    body = random_bytes()
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_client.head_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')


def test_head_object_readonly_token(s3_client, s3_readonly_client, bucket):
    key = random_path()

    body = random_bytes()
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_readonly_client.head_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')


def test_put_object_oneclient_interface_token(s3_client,
                                              s3_oneclient_interface_client,
                                              bucket):
    key = random_path()
    key2 = random_path()

    body = random_bytes()
    etag = hashlib.md5(body).hexdigest()

    s3_oneclient_interface_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_oneclient_interface_client.get_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')

    s3_client.put_object(Bucket=bucket, Key=key2, Body=body)
    res = s3_oneclient_interface_client.get_object(Bucket=bucket, Key=key2)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')


def test_set_content_type(s3_client, bucket):
    key = random_path()

    body = random_bytes()
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body,
                         ContentType='application/pdf')
    res = s3_client.head_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ContentType'] == 'application/pdf')
    assert (res['ETag'] == f'"{etag}"')


def test_autodetect_content_type(s3_client, bucket):
    key = random_path() + ".png"

    body = random_bytes()
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_client.head_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ContentType'] == 'image/png')
    assert (res['ETag'] == f'"{etag}"')


def test_autodetect_unknown_content_type(s3_client, bucket):
    key = random_path() + "unknownextension"

    body = random_bytes()
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_client.head_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ContentType'] == 'application/octet-stream')
    assert (res['ETag'] == f'"{etag}"')


@pytest.mark.skip
def test_copy_object(s3_client, bucket):
    key = random_path()

    body = random_bytes()
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body,
                         ContentType='text/plain')

    res = s3_client.copy_object(Bucket=bucket, CopySource=bucket + "/" + key,
                                Key=f'{key}-copy')

    res = s3_client.get_object(Bucket=bucket, Key=f'{key}-copy')

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')
    assert (res['ContentType'] == 'text/plain')


def test_get_object_presigned(s3_client, bucket):
    key = random_path()

    body = random_bytes()
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body,
                         ContentType='text/plain')

    presigned_url = create_presigned_url(s3_client, bucket, key, 'get_object',
                                         'GET')

    response = requests.get(presigned_url, data=body)

    assert (response.status_code == 200)
    assert (response.headers['ETag'] == f'"{etag}"')
    assert (response.headers['Content-Length'] == str(len(body)))
    assert (response.headers['Access-Control-Allow-Origin'] == '*')
    assert (response.content == body)


@pytest.mark.parametrize(
    "file_size",
    [
        pytest.param(20),
        pytest.param(25*1024*1024)
    ],
)
def test_put_object_presigned(s3_client, bucket, file_size):
    key = random_path()

    body = random_bytes(file_size)
    etag = hashlib.md5(body).hexdigest()

    presigned_url = create_presigned_url(s3_client, bucket, key, 'put_object',
                                         'PUT')

    response = requests.put(presigned_url, data=body)

    assert (response.status_code == 200)
    assert (response.headers['ETag'] == f'"{etag}"')

    res = s3_client.get_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')
    assert (res['Body'].read() == body)


def test_put_object_update_helper_params(s3_client, oneprovider_ip,
                                         onezone_admin_token, bucket,
                                         support_storage_id):
    key = random_path()

    body = random_bytes()
    etag = hashlib.md5(body).hexdigest()

    s3_client.put_object(Bucket=bucket, Key=key, Body=body)
    res = s3_client.get_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')
    assert (res['Body'].read() == body)

    old_pool_name = modify_ceph_storage_param(oneprovider_ip,
                                             onezone_admin_token,
                                             support_storage_id, 'poolName',
                                             'no_such_pool')
    time.sleep(10)

    with pytest.raises(s3_client.exceptions.ClientError) as excinfo:
        s3_client.get_object(Bucket=bucket, Key=key)

    assert 'Internal Server Error' in str(excinfo.value)

    modify_ceph_storage_param(oneprovider_ip, onezone_admin_token,
                              support_storage_id, 'poolName', old_pool_name)

    time.sleep(10)

    res = s3_client.get_object(Bucket=bucket, Key=key)

    assert (res['ContentLength'] == len(body))
    assert (res['ETag'] == f'"{etag}"')
    assert (res['Body'].read() == body)


def test_token_with_path_caveat_to_directory(s3_client, onezone_ip, bucket,
                                             s3_server, secret_access_key,
                                             onezone_admin_token, s3_endpoint):

    space_id = get_space_id(onezone_ip, onezone_admin_token, bucket)
    data_path = f'/{space_id}/dir1/dir2'

    # TODO: Remove when __ones3__ is handled in Oneprovider
    ones3_tmp_path = f'/{space_id}/.__onedata__tmp/__ones3__'

    body = b'TEST'

    s3_client.put_object(Bucket=bucket, Key='dir1/dir2/init.dat', Body=body,
                         ContentType='text/plain')

    # Add test files which should not be accessible through s3_client_admin
    s3_client.put_object(Bucket=bucket, Key='init.dat', Body=body,
                         ContentType='text/plain')
    s3_client.put_object(Bucket=bucket, Key='dir3/init.dat', Body=body,
                         ContentType='text/plain')

    # Create path caveat access token - only operations on '/{bucket}/dir1/dir2'
    # should be allowed
    token = get_user_token_with_path_caveat(onezone_ip, 'admin', 'password',
                                            [data_path, ones3_tmp_path])

    restricted_client = create_s3client(s3_endpoint, token, secret_access_key)

    res = s3_client.get_object(Bucket=bucket, Key='dir1/dir2/init.dat')

    assert (res['ContentLength'] == len(body))
    assert (res['Body'].read() == body)

    restricted_client.put_object(Bucket=bucket, Key='dir1/dir2/test.txt', Body=body,
                         ContentType='text/plain')

    res = s3_client.get_object(Bucket=bucket, Key='dir1/dir2/test.txt')
    assert (res['ContentLength'] == len(body))
    assert (res['Body'].read() == body)

    additional_keys = [f'dir1/dir2/test{i}.txt' for i in range(3)]
    for key in additional_keys:
        restricted_client.put_object(Bucket=bucket, Key=key, Body=body,
                                  ContentType='text/plain')

    expected_keys = {'dir1/dir2/init.dat', 'dir1/dir2/test.txt',
                     *additional_keys}
    res = restricted_client.list_objects_v2(Bucket=bucket, Prefix='dir1/dir2/',
                                          Delimiter='/')
    assert not res['IsTruncated']
    assert res['KeyCount'] == len(expected_keys)
    assert {obj['Key'] for obj in res['Contents']} == expected_keys
    assert all(obj['Size'] == len(body) for obj in res['Contents'])

    res = restricted_client.get_object(Bucket=bucket, Key='dir1/dir2/test.txt')
    assert res['ContentLength'] == len(body)
    assert res['Body'].read() == body

    with pytest.raises(s3_client_admin.exceptions.ClientError) as excinfo:
        restricted_client.put_object(Bucket=bucket, Key='dir3/test.txt',
                                  Body=body, ContentType='text/plain')
    assert excinfo.value.response['Error']['Code'] == 'AccessDenied'
    assert excinfo.value.response['ResponseMetadata']['HTTPStatusCode'] == 403

    res = restricted_client.list_objects_v2(Bucket=bucket, Prefix='',
                                          Delimiter='/')
    assert not res['IsTruncated']
    assert res['KeyCount'] == 1
    assert not res.get('Contents', [])
    assert res['CommonPrefixes'] == [{'Prefix': 'dir1/'}]

    for key in ['init.dat', 'dir3/init.dat']:
        with pytest.raises(s3_client_admin.exceptions.ClientError) as excinfo:
            restricted_client.get_object(Bucket=bucket, Key=key)
        # Objects outside the caveat are hidden from the restricted client.
        assert excinfo.value.response['Error']['Code'] == '404'
        assert excinfo.value.response['ResponseMetadata']['HTTPStatusCode'] == 404


def test_token_with_path_caveat_to_file(s3_client, onezone_ip, bucket,
                                        s3_server, secret_access_key,
                                        onezone_admin_token, s3_endpoint):
    space_id = get_space_id(onezone_ip, onezone_admin_token, bucket)
    key = 'dir1/dir2/test.txt'
    data_path = f'/{space_id}/{key}'

    # TODO: Remove when __ones3__ is handled in Oneprovider
    ones3_tmp_path = f'/{space_id}/.__onedata__tmp/__ones3__'

    body = b'TEST'
    inaccessible_keys = ['dir1/dir2/init.dat', 'dir1/dir2/test.txt.other',
                         'init.dat', 'dir3/init.dat']

    for object_key in [key, *inaccessible_keys]:
        s3_client.put_object(Bucket=bucket, Key=object_key, Body=body,
                             ContentType='text/plain')

    # Allow only the selected file and the staging path required for uploads.
    token = get_user_token_with_path_caveat(
        onezone_ip, 'admin', 'password',
        [data_path, ones3_tmp_path])
    restricted_client = create_s3client(s3_endpoint, token, secret_access_key)

    res = restricted_client.get_object(Bucket=bucket, Key=key)
    assert res['ContentLength'] == len(body)
    assert res['Body'].read() == body

    res = restricted_client.list_objects_v2(Bucket=bucket, Prefix='dir1/dir2/',
                                            Delimiter='/')
    assert not res['IsTruncated']
    assert res['KeyCount'] == 1
    assert [obj['Key'] for obj in res['Contents']] == [key]
    assert res['Contents'][0]['Size'] == len(body)

    res = restricted_client.list_objects_v2(Bucket=bucket, Prefix='',
                                            Delimiter='/')
    assert not res['IsTruncated']
    assert res['KeyCount'] == 1
    assert not res.get('Contents', [])
    assert res['CommonPrefixes'] == [{'Prefix': 'dir1/'}]

    updated_body = b'UPDATED TEST'
    for object_key in ['dir1/dir2/new.txt', 'dir3/new.txt', *inaccessible_keys]:
        with pytest.raises(restricted_client.exceptions.ClientError) as excinfo:
            restricted_client.put_object(Bucket=bucket, Key=object_key,
                                         Body=updated_body,
                                         ContentType='text/plain')
        assert excinfo.value.response['Error']['Code'] == 'AccessDenied'
        assert excinfo.value.response['ResponseMetadata']['HTTPStatusCode'] == 403

    for object_key in inaccessible_keys:
        with pytest.raises(restricted_client.exceptions.ClientError) as excinfo:
            restricted_client.get_object(Bucket=bucket, Key=object_key)
        # Objects outside the caveat are hidden from the restricted client.
        assert excinfo.value.response['Error']['Code'] == '404'
        assert excinfo.value.response['ResponseMetadata']['HTTPStatusCode'] == 404

        res = s3_client.get_object(Bucket=bucket, Key=object_key)
        assert res['Body'].read() == body

    restricted_client.put_object(Bucket=bucket, Key=key, Body=updated_body,
                                 ContentType='text/plain')
    for client in [restricted_client, s3_client]:
        res = client.get_object(Bucket=bucket, Key=key)
        assert res['ContentLength'] == len(updated_body)
        assert res['Body'].read() == updated_body
