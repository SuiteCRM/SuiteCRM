<?php
/**
 *
 * SugarCRM Community Edition is a customer relationship management program developed by
 * SugarCRM, Inc. Copyright (C) 2004-2013 SugarCRM Inc.
 *
 * SuiteCRM is an extension to SugarCRM Community Edition developed by SalesAgility Ltd.
 * Copyright (C) 2011 - 2018 SalesAgility Ltd.
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU Affero General Public License version 3 as published by the
 * Free Software Foundation with the addition of the following permission added
 * to Section 15 as permitted in Section 7(a): FOR ANY PART OF THE COVERED WORK
 * IN WHICH THE COPYRIGHT IS OWNED BY SUGARCRM, SUGARCRM DISCLAIMS THE WARRANTY
 * OF NON INFRINGEMENT OF THIRD PARTY RIGHTS.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
 * FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more
 * details.
 *
 * You should have received a copy of the GNU Affero General Public License along with
 * this program; if not, see http://www.gnu.org/licenses or write to the Free
 * Software Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA
 * 02110-1301 USA.
 *
 * You can contact SugarCRM, Inc. headquarters at 10050 North Wolfe Road,
 * SW2-130, Cupertino, CA 95014, USA. or at email address contact@sugarcrm.com.
 *
 * The interactive user interfaces in modified source and object code versions
 * of this program must display Appropriate Legal Notices, as required under
 * Section 5 of the GNU Affero General Public License version 3.
 *
 * In accordance with Section 7(b) of the GNU Affero General Public License version 3,
 * these Appropriate Legal Notices must retain the display of the "Powered by
 * SugarCRM" logo and "Supercharged by SuiteCRM" logo. If the display of the logos is not
 * reasonably feasible for technical reasons, the Appropriate Legal Notices must
 * display the words "Powered by SugarCRM" and "Supercharged by SuiteCRM".
 */

 require_once('ModuleInstall/PackageManager/PackageManagerDisplay.php');
 require_once('ModuleInstall/PackageManager/PackageManager.php');
 #[\AllowDynamicProperties]
 class PackageController
 {
     public $_pm;

     /**
      * Constructor: this class is called from the ajax call and handles invoking the correct
      * functionality on the server.
      */
     public function __construct()
     {
         $this->_pm = new PackageManager();
     }

     public function getLicenseText()
     {
         $json = getJSONobj();
         $file = '';
         if (isset($_REQUEST['file'])) {
             $file = hashToFile($_REQUEST['file']);
         }
         $GLOBALS['log']->debug("FILE : ".$file);
         echo 'result = ' . $json->encode(array('license_display' => PackageManagerDisplay::buildLicenseOutput($file)));
     }

     /**
      *  build the list of modules that are currently in the staging area waiting to be installed
      */
     public function getPackagesInStaging()
     {
         $packages = $this->_pm->getPackagesInStaging('module');
         $json = getJSONobj();

         echo 'result = ' . $json->encode(array('packages' => $packages));
     }

     /**
      *  build the list of modules that are currently in the staging area waiting to be installed
      */
     public function performInstall()
     {
         $file = '';
         if (isset($_REQUEST['file'])) {
             $file = hashToFile($_REQUEST['file']);
         }
         if (!empty($file)) {
             $this->_pm->performInstall($file);
         }
         $json = getJSONobj();

         echo 'result = ' . $json->encode(array('result' => 'success'));
     }

     /**
      * Remove metadata files such as foo-manifest
      * Enter description here ...
      * @param unknown_type $file
      * @param unknown_type $meta
      */
     protected function rmMetaFile($file, $meta)
     {
         $metafile = pathinfo($file, PATHINFO_DIRNAME)."/". pathinfo($file, PATHINFO_FILENAME)."-$meta.php";
         if (file_exists($metafile)) {
             unlink($metafile);
         }
     }

     public function remove()
     {
         $json = getJSONobj();
         $file = '';

         if (isset($_REQUEST['file'])) {
             $file = urldecode(hashToFile($_REQUEST['file']));
         }
         $GLOBALS['log']->debug("FILE TO REMOVE: ".$file);
         if (!empty($file)) {
             unlink($file);
             foreach (array("manifest", "icon") as $meta) {
                 $this->rmMetaFile($file, $meta);
             }
         }
         echo 'result = ' . $json->encode(array('result' => 'true'));
     }
 }
