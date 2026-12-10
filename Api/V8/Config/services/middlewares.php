<?php

use Api\Core\Config\ApiConfig;
use Api\V8\BeanDecorator\BeanManager;
use Api\V8\OAuth2\Entity\AccessTokenEntity;
use Api\V8\OAuth2\Entity\ClientEntity;
use Api\V8\OAuth2\Repository\AccessTokenRepository;
use Api\V8\OAuth2\Repository\AuthCodeRepository;
use Api\V8\OAuth2\Repository\ClientRepository;
use Api\V8\OAuth2\Repository\RefreshTokenRepository;
use Api\V8\OAuth2\Repository\ScopeRepository;
use Api\V8\OAuth2\Repository\UserRepository;
use League\OAuth2\Server\Grant\ClientCredentialsGrant;
use Psr\Container\ContainerInterface as Container;
use League\OAuth2\Server\AuthorizationServer;
use League\OAuth2\Server\Grant\AuthCodeGrant;
use League\OAuth2\Server\Grant\PasswordGrant;
use League\OAuth2\Server\Exception\OAuthServerException;
use League\OAuth2\Server\Grant\RefreshTokenGrant;
use Psr\Http\Message\ServerRequestInterface;
use League\OAuth2\Server\ResourceServer;
use Api\Core\Loader\CustomLoader;
use Api\V8\Helper\OsHelper;
use League\OAuth2\Server\CryptKey;

return CustomLoader::mergeCustomArray([
    AuthorizationServer::class => static function (Container $container) {
        // base dir must exist in entryPoint.php
        $baseDir = $GLOBALS['BASE_DIR'];

        $shouldCheckPermissions = OsHelper::getOS() !== OsHelper::OS_WINDOWS;

	    $oauth2EncKey = $GLOBALS['sugar_config']['oauth2_encryption_key'] ?? '';
	    if (empty($oauth2EncKey)) {
		    if (isset($GLOBALS['log'])) {
			    $GLOBALS['log']->fatal('CRITICAL: `oauth2_encryption_key` not set in config.php. OAuth2 API disabled.');
		    }
		    throw new \RuntimeException(
			    'OAuth2 encryption key is not configured. '
			    . 'Please run a config rebuild or set oauth2_encryption_key in config.php.'
		    );
	    }

        $server = new AuthorizationServer(
            new ClientRepository(
                new ClientEntity(),
                $container->get(BeanManager::class)
            ),
            new AccessTokenRepository(
                new AccessTokenEntity(),
                $container->get(BeanManager::class)
            ),
            new ScopeRepository(),
            new CryptKey(
                sprintf('file://%s/%s', $baseDir, ApiConfig::OAUTH2_PRIVATE_KEY),
                null,
                $shouldCheckPermissions
            ),
	        $oauth2EncKey
        );

        // Client credentials grant
        $server->enableGrantType(
            new ClientCredentialsGrant(),
            new DateInterval('PT1H')
        );

        // Password credentials grant
        $server->enableGrantType(
            new PasswordGrant(
                new UserRepository($container->get(BeanManager::class)),
                new RefreshTokenRepository($container->get(BeanManager::class))
            ),
            new DateInterval('PT1H')
        );

        $refreshGrant = new class (new RefreshTokenRepository($container->get(BeanManager::class))) extends RefreshTokenGrant {
            protected function validateOldRefreshToken(ServerRequestInterface $request, $clientId)
            {
                $refreshTokenData = parent::validateOldRefreshToken($request, $clientId);

                if (
                    !$this->refreshTokenRepository->isRefreshTokenBoundToClaims(
                        $refreshTokenData['refresh_token_id'] ?? null,
                        $refreshTokenData['user_id'] ?? null,
                        $refreshTokenData['client_id'] ?? null,
                        $refreshTokenData['access_token_id'] ?? null
                    )
                ) {
                    throw OAuthServerException::invalidRefreshToken('Token has been revoked');
                }

                return $refreshTokenData;
            }
        };

        $refreshGrant->setRefreshTokenTTL(new DateInterval('P1M'));

        $server->enableGrantType(
            $refreshGrant,
            new DateInterval('PT1H')
        );

        // Authorization code grant
        $server->enableGrantType(
            new AuthCodeGrant(
                new AuthCodeRepository($container->get(BeanManager::class)),
                new RefreshTokenRepository($container->get(BeanManager::class)),
                new \DateInterval('PT10M')
            ),
            new \DateInterval('PT1H')
        );

        return $server;
    },
    ResourceServer::class => static function (Container $container) {
        $baseDir = $GLOBALS['BASE_DIR'];

        $shouldCheckPermissions = OsHelper::getOS() !== OsHelper::OS_WINDOWS;

        return new ResourceServer(
            new AccessTokenRepository(
                new AccessTokenEntity(),
                $container->get(BeanManager::class)
            ),
            new CryptKey(
                sprintf('file://%s/%s', $baseDir, ApiConfig::OAUTH2_PUBLIC_KEY),
                null,
                $shouldCheckPermissions
            )
        );
    },
], basename(__FILE__));
