import unittest

import MITgcmutils as mit


class TestMNCExports(unittest.TestCase):
    def test_restore_keys_from_package(self):
        data = {'xC': [1], 'hFacC': [2], 'temperature': [3]}
        restored = mit.restore_MNC_keys(data)
        self.assertEqual(restored, {'XC': [1], 'HFacC': [2], 'temperature': [3]})

    def test_public_names_are_available(self):
        for name in mit.__all__:
            with self.subTest(name=name):
                self.assertTrue(hasattr(mit, name))
